{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The history of a workspace's notebooks, kept on disk under
@.sabela/history/@ beside the workspace's other working files, so it outlives
the page, the kernel and the server. One file per notebook holds its actions,
oldest first; the oldest are dropped past a cap.
-}
module Sabela.History.Store (
    HistoryStore,
    newHistoryStore,
    beginAction,
    commitAction,
    flushAmbient,
    listActions,
    latestUndoable,
    latestRedoable,
    findAction,
    markUndone,
    rebase,
    rebaseOn,
    ageLastAction,
) where

import Control.Concurrent.MVar (
    MVar,
    modifyMVar,
    modifyMVar_,
    newMVar,
    readMVar,
 )
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.Aeson (eitherDecodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))

import Sabela.History

maxActions :: Int
maxActions = 200

{- | A key for one sitting at something (a filter being chosen, say): every
change made under it is one step however long the sitting lasts, for as long
as nothing else has been done in between.
-}
sitting :: Text -> Bool
sitting = T.isPrefixOf "sitting:"

-- | Actions sharing a key within this many seconds are one step.
coalesceSeconds :: Double
coalesceSeconds = 8

data HState = HState
    { hsNotebook :: Text
    , hsActions :: [Action]
    , hsBase :: Maybe Snapshot
    -- ^ The notebook as of the last thing recorded.
    , hsPending :: Maybe (Text, Text, Snapshot)
    -- ^ An action that has begun: its label, its key, and where it started.
    }

data HistoryStore = HistoryStore {hsWorkDir :: FilePath, hsVar :: MVar HState}

newHistoryStore :: FilePath -> IO HistoryStore
newHistoryStore workDir = HistoryStore workDir <$> newMVar (HState "" [] Nothing Nothing)

historyDir :: FilePath -> FilePath
historyDir workDir = workDir </> ".sabela" </> "history"

journalPath :: FilePath -> Text -> FilePath
journalPath workDir nb = historyDir workDir </> T.unpack (slug nb) <> ".json"
  where
    slug = T.map (\c -> if isAlphaNum c || c == '.' || c == '-' then c else '_')

loadActions :: FilePath -> Text -> IO [Action]
loadActions workDir nb = do
    let path = journalPath workDir nb
    exists <- doesFileExist path
    if not exists
        then pure []
        else do
            r <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
            pure (either (const []) (either (const []) id . eitherDecodeStrict') r)

-- | Written whole and moved into place, so a crash never leaves half a file.
saveActions :: FilePath -> Text -> [Action] -> IO ()
saveActions workDir nb actions = do
    let dir = historyDir workDir
        path = journalPath workDir nb
    r <- try $ do
        createDirectoryIfMissing True dir
        ignored <- doesFileExist (dir </> ".gitignore")
        unless ignored (writeFile (dir </> ".gitignore") "*\n")
        LBS.writeFile (path <> ".tmp") (encode actions)
        renameFile (path <> ".tmp") path
    case r of
        Left (_ :: SomeException) -> pure ()
        Right () -> pure ()

-- | Switch to this notebook's history if another was open.
onNotebook :: HistoryStore -> Text -> HState -> IO HState
onNotebook store nb st
    | hsNotebook st == nb = pure st
    | otherwise = do
        actions <- loadActions (hsWorkDir store) nb
        pure (HState nb actions Nothing Nothing)

now :: IO Double
now = realToFrac <$> getPOSIXTime

nextId :: [Action] -> Int
nextId actions = 1 + maximum (0 : map acId actions)

{- | Add an action, folding it into the one before when both carry the same
key and came close together: a run of tweaks to one chart is one step.
-}
record :: Text -> Text -> Double -> [Change] -> [Action] -> [Action]
record label key t changes actions
    | null changes = actions
    | otherwise = case reverse actions of
        (prev : older)
            | not (T.null key)
            , acKey prev == key
            , not (acUndone prev)
            , sitting key || t - acTime prev <= coalesceSeconds
            , let (merged, sameKind) = mergeChanges (acChanges prev) changes ->
                reverse older
                    ++ [ prev
                            { acLabel = if sameKind then label else acLabel prev
                            , acTime = t
                            , acChanges = merged
                            }
                       ]
        _ ->
            trim (dropRedo actions ++ [Action (nextId actions) label key t changes False])
  where
    trim as = drop (length as - maxActions) as
    -- Doing something new gives up what had been undone.
    dropRedo = filter (not . acUndone)

{- | Two steps as one. A run of edits to the same cells becomes one edit
from first to last, under the newer step's name. Anything else (a join, then
the chart drawn from it) is the first step's changes followed by the
second's, under the first step's name; undoing takes them back in reverse.
-}
mergeChanges :: [Change] -> [Change] -> ([Change], Bool)
mergeChanges old new
    | all isEdit old && all isEdit new && map chId old == map chId new =
        ([Edited i b a | (Edited i b _, Edited _ _ a) <- zip old new], True)
    | otherwise = (old ++ new, False)
  where
    isEdit ch = case ch of
        Edited{} -> True
        _ -> False

{- | Record what has changed outside any action since the last thing
recorded (typing in a cell, say) as a step of its own.
-}
flushAmbient :: HistoryStore -> Text -> Snapshot -> IO ()
flushAmbient store nb cur = modifyMVar_ (hsVar store) $ \st0 -> do
    st <- onNotebook store nb st0
    t <- now
    let changes = maybe [] (`diffSnapshots` cur) (hsBase st)
        actions = record (ambientLabel changes) "" t changes (hsActions st)
    unless (null changes) (saveActions (hsWorkDir store) nb actions)
    pure st{hsActions = actions, hsBase = Just cur}

ambientLabel :: [Change] -> Text
ambientLabel changes = case changes of
    [Edited{}] -> "Edited a cell"
    [Inserted{}] -> "Added a cell"
    [Removed{}] -> "Removed a cell"
    _ -> "Edited the notebook"

beginAction :: HistoryStore -> Text -> Text -> Text -> Snapshot -> IO ()
beginAction store nb label key cur = do
    flushAmbient store nb cur
    modifyMVar_ (hsVar store) $ \st -> pure st{hsPending = Just (label, key, cur)}

-- | Close the open action; the step recorded, if it changed anything.
commitAction :: HistoryStore -> Text -> Snapshot -> IO (Maybe Action)
commitAction store nb cur = modifyMVar (hsVar store) $ \st0 -> do
    st <- onNotebook store nb st0
    case hsPending st of
        Nothing -> pure (st, Nothing)
        Just (label, key, start) -> do
            t <- now
            let changes = diffSnapshots start cur
                actions = record label key t changes (hsActions st)
            unless (null changes) (saveActions (hsWorkDir store) nb actions)
            pure
                ( st{hsActions = actions, hsBase = Just cur, hsPending = Nothing}
                , if null changes then Nothing else Just (last actions)
                )

listActions :: HistoryStore -> Text -> IO [Action]
listActions store nb = modifyMVar (hsVar store) $ \st0 -> do
    st <- onNotebook store nb st0
    pure (st, hsActions st)

latestUndoable :: HistoryStore -> IO (Maybe Action)
latestUndoable store = find (not . acUndone) . reverse . hsActions <$> readMVar (hsVar store)

-- | The oldest step still undone: the one undone last, which a redo brings back.
latestRedoable :: HistoryStore -> IO (Maybe Action)
latestRedoable store = find acUndone . hsActions <$> readMVar (hsVar store)

findAction :: HistoryStore -> Int -> IO (Maybe Action)
findAction store i = find ((== i) . acId) . hsActions <$> readMVar (hsVar store)

-- | Mark a step undone (or done again), and take the notebook as it now is.
markUndone :: HistoryStore -> Int -> Bool -> Snapshot -> IO ()
markUndone store i undone cur = modifyMVar_ (hsVar store) $ \st -> do
    let actions = [if acId a == i then a{acUndone = undone} else a | a <- hsActions st]
    saveActions (hsWorkDir store) (hsNotebook st) actions
    pure st{hsActions = actions, hsBase = Just cur}

-- | Take the notebook as it now is as the starting point, recording nothing.
rebase :: HistoryStore -> Snapshot -> IO ()
rebase store cur = modifyMVar_ (hsVar store) $ \st -> pure st{hsBase = Just cur}

{- | A notebook was opened from disk: switch to its history and take what was
read as the starting point, so opening is never recorded as a change.
-}
rebaseOn :: HistoryStore -> Text -> Snapshot -> IO ()
rebaseOn store nb cur = modifyMVar_ (hsVar store) $ \st0 -> do
    st <- onNotebook store nb st0
    pure st{hsBase = Just cur, hsPending = Nothing}

-- | Make the latest step older by this many seconds. For tests of time.
ageLastAction :: HistoryStore -> Double -> IO ()
ageLastAction store by = modifyMVar_ (hsVar store) $ \st -> pure $ case reverse (hsActions st) of
    (a : older) -> st{hsActions = reverse older ++ [a{acTime = acTime a - by}]}
    [] -> st
