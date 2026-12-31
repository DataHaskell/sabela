{-# LANGUAGE OverloadedStrings #-}

{- | The notebook's history over HTTP. The page opens an action around each
thing the user does and closes it after, and whatever changed in between is
one step; anything changed outside an action is picked up as a step of its
own the next time history is touched. Undoing a step puts back the cells and
component files it changed and runs what that affects.
-}
module Sabela.Server.History (
    historyBeginH,
    historyCommitH,
    historyListH,
    historyUndoH,
    snapshotOf,
    undoActionById,
) where

import Control.Concurrent (forkIO)
import Control.Monad (forM, forM_, replicateM, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Servant (Handler)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath (takeDirectory, (</>))

import Sabela.Api.History
import Sabela.Components (Component (..), listComponents, syncComponentsCabal)
import Sabela.Handlers (ReactiveNotebook (..))
import Sabela.Handlers.Plan (executeFullRestart)
import Sabela.Handlers.Shared (bumpGeneration)
import Sabela.History
import Sabela.History.Store
import Sabela.Model (Cell (..), CellType (..), Notebook (..))
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..), broadcastNotebook)
import Sabela.State.Environment (Environment (..))
import Sabela.State.NotebookStore (freshCellId, modifyNotebook, readNotebook)

workDirOf :: App -> FilePath
workDirOf = envWorkDir . appEnv

-- | The notebook's cells and the workspace's component modules, as they stand.
snapshotOf :: App -> IO (Text, Snapshot)
snapshotOf app = do
    nb <- readNotebook (appNotebook app)
    comps <- listComponents (workDirOf app)
    files <- forM comps $ \c -> do
        src <- TIO.readFile (workDirOf app </> cmPath c)
        pure (cmPath c, src)
    pure (nbTitle nb, Snapshot (map snap (nbCells nb)) (M.fromList files))
  where
    snap c =
        CellSnap
            (cellId c)
            (T.pack (show (cellType c)))
            (T.pack (show (cellLang c)))
            (cellSource c)

historyBeginH :: App -> HistoryBegin -> Handler ()
historyBeginH app (HistoryBegin label key) = liftIO $ do
    (nb, cur) <- snapshotOf app
    beginAction (appHistory app) nb label (fromMaybe "" key) cur

historyCommitH :: App -> Handler (Maybe ActionInfo)
historyCommitH app = liftIO $ do
    (nb, cur) <- snapshotOf app
    fmap info <$> commitAction (appHistory app) nb cur

historyListH :: App -> Handler [ActionInfo]
historyListH app = liftIO $ do
    (nb, cur) <- snapshotOf app
    flushAmbient (appHistory app) nb cur
    reverse . map info <$> listActions (appHistory app) nb

info :: Action -> ActionInfo
info a =
    ActionInfo
        { aiId = acId a
        , aiLabel = acLabel a
        , aiTime = acTime a
        , aiUndone = acUndone a
        , aiCells = length [() | ch <- acChanges a, not (isFile ch)]
        , aiFiles = length (filter isFile (acChanges a))
        }
  where
    isFile ch = case ch of
        FileChanged{} -> True
        _ -> False

historyUndoH :: App -> ReactiveNotebook -> UndoRequest -> Handler UndoResult
historyUndoH app rn req = liftIO $ do
    (nb, cur) <- snapshotOf app
    flushAmbient (appHistory app) nb cur
    target <- case urId req of
        Just i -> findAction (appHistory app) i
        Nothing
            | urRedo req -> latestRedoable (appHistory app)
            | otherwise -> latestUndoable (appHistory app)
    case target of
        Nothing ->
            pure
                ( UndoResult
                    False
                    ""
                    [if urRedo req then "Nothing to redo." else "Nothing to undo."]
                    False
                    []
                )
        Just a
            | acUndone a == urRedo req ->
                applyStep app (Just rn) (urForce req) (urRedo req) a
            | otherwise ->
                pure
                    ( UndoResult
                        False
                        (acLabel a)
                        ["That step is already " <> (if urRedo req then "in place." else "undone.")]
                        False
                        []
                    )

-- | Undo a step by id without a page asking: used when a save has failed.
undoActionById :: App -> Int -> IO Bool
undoActionById app i = do
    target <- findAction (appHistory app) i
    case target of
        Just a | not (acUndone a) -> urOk <$> applyStep app Nothing True False a
        _ -> pure False

{- | Put a step's changes back (or on again), then run what that affects: a
restart when packages or components changed, the touched cells otherwise.
With no reactive notebook to hand, the caller is already restarting.
-}
applyStep ::
    App -> Maybe ReactiveNotebook -> Bool -> Bool -> Action -> IO UndoResult
applyStep app mRn force redo a = do
    (_, cur) <- snapshotOf app
    let changes = if redo then acChanges a else map invertChange (reverse (acChanges a))
    fresh <- replicateM (length changes) (freshCellId (appNotebook app))
    case applyChanges force fresh changes cur of
        Left conflicts -> do
            (nb, _) <- snapshotOf app
            later <-
                if redo then pure [] else laterStepsOn a <$> listActions (appHistory app) nb
            pure
                ( UndoResult
                    False
                    (acLabel a)
                    (map cfMessage conflicts)
                    False
                    [(acId s, acLabel s) | s <- later]
                )
        Right new -> do
            writeSnapshot app cur new
            (_, after) <- snapshotOf app
            markUndone (appHistory app) (acId a) (not redo) after
            broadcastNotebook app
            let restart = restartNeeded changes
            forM_ mRn $ \rn ->
                if restart
                    then do
                        gen <- bumpGeneration app
                        void (forkIO (executeFullRestart app gen))
                    else void . forkIO $ forM_ (touchedCells cur new) (rnRunCell rn)
            pure (UndoResult True (acLabel a) [] (restart && isJust mRn) [])

-- | Cells that are new or say something different, and are still there.
touchedCells :: Snapshot -> Snapshot -> [Int]
touchedCells before after =
    [ csId c
    | c <- snCells after
    , csType c == "CodeCell"
    , lookup (csId c) [(csId b, csSource b) | b <- snCells before]
        /= Just (csSource c)
    ]

-- | Make the notebook and the component files match the snapshot.
writeSnapshot :: App -> Snapshot -> Snapshot -> IO ()
writeSnapshot app before after = do
    modifyNotebook (appNotebook app) $ \nb ->
        let old = M.fromList [(cellId c, c) | c <- nbCells nb]
         in nb{nbCells = map (cellFor old) (snCells after)}
    let dir = workDirOf app
        paths = M.keys (M.union (snFiles before) (snFiles after))
        changed = [p | p <- paths, M.lookup p (snFiles before) /= M.lookup p (snFiles after)]
    forM_ changed $ \p -> case M.lookup p (snFiles after) of
        Just src -> do
            createDirectoryIfMissing True (takeDirectory (dir </> p))
            TIO.writeFile (dir </> p) src
        Nothing -> do
            exists <- doesFileExist (dir </> p)
            when exists (removeFile (dir </> p))
    unless (null changed) (syncComponentsCabal dir)
  where
    cellFor old s = case M.lookup (csId s) old of
        Just c
            | cellSource c == csSource s -> c
            | otherwise ->
                c
                    { cellSource = csSource s
                    , cellOutputs = []
                    , cellError = Nothing
                    , cellDirty = True
                    }
        Nothing ->
            Cell
                (csId s)
                (if csType s == "ProseCell" then ProseCell else CodeCell)
                ( case csLang s of
                    "Python" -> ST.Python
                    "R" -> ST.R
                    _ -> ST.Haskell
                )
                (csSource s)
                []
                Nothing
                True
