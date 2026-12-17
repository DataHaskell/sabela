{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- | The persistent cell cache, as the plan runner uses it.

Before a plan's cells run, 'prepareCellCache' keys every cell, looks up and
verifies the entries of the @-- cache: persist@ cells about to run, and starts
the kernel decoding their values in the background. Each such cell then either
restores ('restoreCell': the rewritten cell binds the stored values and its
stored output is replayed) or runs and is recorded ('recordCell'). Any doubt —
a damaged entry, a restore the kernel refuses, a type that changed — ends in
the cell simply running, never in a wrong value.
-}
module Sabela.Handlers.CellCache (
    CacheMode (..),
    Runner (..),
    prepareCellCache,
    finishCellCache,
    cacheModeFor,
    restoreCell,
    recordCell,
    requestRecompute,
    clearCellCache,
    prefetchOrder,
    cachedReplaySources,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracketOnError, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.IORef (
    atomicModifyIORef',
    modifyIORef',
    newIORef,
    readIORef,
    writeIORef,
 )
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import System.Directory (getFileSize)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Text.Read (readMaybe)

import Sabela.Api (RunResult (..))
import Sabela.Cache.Directive (CacheDirective (..), cacheDirective)
import Sabela.Cache.Disk
import Sabela.Cache.Key
import Sabela.Cache.Rewrite
import Sabela.Cache.State
import Sabela.Handlers.Lifecycle (loadSabelaPrelude)
import Sabela.Handlers.Shared (broadcast, debugLog, isCurrentGen)
import Sabela.Model (Cell (..), CellError, Notebook (..), NotebookEvent (..))
import Sabela.Output.Optional (
    OptionalDisplay (..),
    lazyCacheDisplays,
    wantedBy,
 )
import Sabela.Parse (CellSymbols (..), cellNames, cellSymbols)
import Sabela.Reactivity (haskellCodeCells)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..))
import Sabela.State.BridgeStore (getBridgeValues)
import Sabela.State.Environment (Environment (..))
import Sabela.State.NotebookStore (readNotebook)
import Sabela.State.SessionManager (getHaskellSession)
import Sabela.State.WidgetStore (getWidgetValues)
import Sabela.Topo (buildDefMap, buildDepGraph)

-- | How the executor runs a cell, handed in so this module need not import it.
data Runner = Runner
    { runRaw :: Cell -> IO (RunResult, [CellError], Text)
    -- ^ Run a cell, returning its parsed result and raw stdout.
    , replay :: Int -> Text -> IO (RunResult, [CellError])
    -- ^ Turn a cell's stored raw stdout back into a result, bridge exports included.
    }

data CacheMode
    = NoCache
    | Restore PlanCache Text FilePath Manifest
    | -- | key, and whether to replace an existing entry (an explicit Run)
      Record PlanCache Text Bool

-- Planning ----------------------------------------------------------------------

{- | Key the notebook and verify the entries the coming cells could restore,
then start decoding them. Does nothing for a notebook with no persist cells.
-}
prepareCellCache :: App -> Int -> [Cell] -> IO ()
prepareCellCache app gen toRun = do
    bypass <- atomicModifyIORef' (ccsBypass (appCellCache app)) (S.empty,)
    nb <- readNotebook (appNotebook app)
    let code = haskellCodeCells nb
        persist = S.fromList [cellId c | c <- code, cdPersist (cacheDirective (cellSource c))]
    if S.null persist
        then writeIORef (ccsPlan (appCellCache app)) Nothing
        else do
            mSess <- getHaskellSession (appSessions app)
            forM_ mSess $ \backend ->
                forM_ (filter (wantedBy nb) lazyCacheDisplays) $ \od ->
                    void
                        ( try (ST.sbRunBlock backend (odDefs od)) ::
                            IO (Either SomeException (Text, Text))
                        )
            root <- ensureRoot app
            writeIORef (ccsKernelCrashed (appCellCache app)) False
            (keys, extras, deps) <- computeKeys app code
            let candidates =
                    [ (cellId c, k)
                    | c <- toRun
                    , cellId c `S.member` persist
                    , not (cellId c `S.member` bypass)
                    , Just k <- [M.lookup (cellId c) keys]
                    ]
            found <- concurrently [lookupEntry root k | (_, k) <- candidates]
            notes <- newIORef M.empty
            hits <- fmap (M.fromList . concat) . forM (zip candidates found) $ \((cid, _), r) ->
                case r of
                    Right hit -> pure [(cid, hit)]
                    Left "no entry" -> pure []
                    Left why -> do
                        debugLog app ("[cache] cell " <> tshow cid <> ": entry discarded: " <> why)
                        modifyIORef'
                            notes
                            (M.insert cid ("the cached entry was unusable (" <> why <> ")"))
                        pure []
            let pc = PlanCache gen root keys extras persist hits bypass notes
            writeIORef (ccsPlan (appCellCache app)) (Just pc)
            debugLog app $
                "[cache] plan: "
                    <> tshow (S.size persist)
                    <> " persist cells, "
                    <> tshow (M.size hits)
                    <> " hits"
            unless (M.null hits) (startPrefetch app (prefetchOrderWithDeps deps toRun hits))

-- | Drop the plan's cache state, free unrestored prefetches, and trim the cache.
finishCellCache :: App -> IO ()
finishCellCache app = do
    mpc <- atomicModifyIORef' (ccsPlan (appCellCache app)) (Nothing,)
    case mpc of
        Nothing -> pure ()
        Just pc -> do
            crashed <- readIORef (ccsKernelCrashed (appCellCache app))
            when (crashed && not (M.null (pcHits pc))) $ do
                debugLog
                    app
                    "[cache] the kernel crashed while restoring; discarding this plan's entries"
                mapM_ (discardEntry (pcRoot pc) . mKey . snd) (M.elems (pcHits pc))
            unless (M.null (pcHits pc) || crashed) $
                silently app "Sabela.Notebook.Cache.discardPrefetched"
            void $ forkIO $ do
                cap <- maxBytes
                _ <- try (evictOver (pcRoot pc) cap) :: IO (Either SomeException ())
                pure ()

{- | The order hits are decoded in. A cell that has to run waits on the values
it reads, so the hits upstream of any such cell come first; the rest follow
in the order their cells restore. The kernel starts decodes in list order.
-}
prefetchOrder ::
    [Cell] -> [Cell] -> M.Map Int (FilePath, Manifest) -> [(FilePath, Manifest)]
prefetchOrder code = prefetchOrderWithDeps (buildDepGraph (fst (buildDefMap code)) code)

prefetchOrderWithDeps ::
    M.Map Int (S.Set Int) ->
    [Cell] ->
    M.Map Int (FilePath, Manifest) ->
    [(FilePath, Manifest)]
prefetchOrderWithDeps deps toRun hits =
    [hit | (_, cid) <- sortOn fst ranked, Just hit <- [M.lookup cid hits]]
  where
    misses = [cellId c | c <- toRun, not (cellId c `M.member` hits)]
    needed = upstreamOf deps misses
    ranked =
        [ ((not (cid `S.member` needed), pos), cid)
        | (pos, c) <- zip [0 :: Int ..] toRun
        , let cid = cellId c
        , cid `M.member` hits
        ]

-- | Every cell the given cells read from, directly or through others.
upstreamOf :: M.Map Int (S.Set Int) -> [Int] -> S.Set Int
upstreamOf deps = go S.empty
  where
    go seen [] = seen
    go seen (c : rest) =
        let ups = S.toList (M.findWithDefault S.empty c deps)
            new = filter (`S.notMember` seen) ups
         in go (foldr S.insert seen new) (new ++ rest)

startPrefetch :: App -> [(FilePath, Manifest)] -> IO ()
startPrefetch app hits = do
    loadSabelaPrelude app
    let items =
            [ "("
                <> quote (dir </> slotFileName s)
                <> ", "
                <> quote (T.unpack (smCodec s))
                <> ", "
                <> tshow (smSize s)
                <> ")"
            | (dir, m) <- hits
            , s <- mSlots m
            ]
    unless (null items) $
        silently
            app
            ("Sabela.Notebook.Cache.prefetch [" <> T.intercalate ", " items <> "]")

{- | Every Haskell code cell's key, and the outside inputs each was computed
from (widgets, bridge values it reads, files it names).
-}
computeKeys ::
    App -> [Cell] -> IO (M.Map Int Text, M.Map Int Text, M.Map Int (S.Set Int))
computeKeys app code = do
    env <- envFingerprint (envReplProjectDir (appEnv app))
    let syms = M.fromList [(cellId c, cellSymbols (cellSource c)) | c <- code]
        deps = depGraphFromSymbols syms code
        usesOf c = maybe S.empty csUses (M.lookup (cellId c) syms)
    extras <-
        M.fromList
            <$> forM code (\c -> (,) (cellId c) . fst <$> cellExtraWithUses app (usesOf c) c)
    pure (cellKeysWithDeps env (ambientText code) extras deps code, extras, deps)

-- | One cell's outside inputs, and whether any file among them is too fresh to trust.
cellExtra :: App -> Cell -> IO (Text, Bool)
cellExtra app c = cellExtraWithUses app (snd (cellNames (cellSource c))) c

cellExtraWithUses :: App -> S.Set Text -> Cell -> IO (Text, Bool)
cellExtraWithUses app uses c = do
    widgets <- getWidgetValues (appWidgets app) (cellId c)
    bridge <- getBridgeValues (appBridge app)
    let src = cellSource c
        bridgeUsed =
            [ (n, v)
            | (n, v) <- M.toList bridge
            , ("_bridge_" <> n) `S.member` uses
            ]
        paths = literalPaths src ++ cdWatch (cacheDirective src)
    prints <- forM paths (fileFingerprint . (envWorkDir (appEnv app) </>))
    pure
        ( T.unlines
            [ tshow (M.toList widgets)
            , tshow bridgeUsed
            , T.unlines (map fst prints)
            ]
        , any snd prints
        )

-- Per cell ----------------------------------------------------------------------

-- | What to do with this cell in the current plan.
cacheModeFor :: App -> Int -> Cell -> IO CacheMode
cacheModeFor app gen cell = do
    mpc <- readIORef (ccsPlan (appCellCache app))
    case mpc of
        Just pc
            | pcGen pc == gen
            , cellId cell `S.member` pcPersist pc
            , Just key <- M.lookup (cellId cell) (pcKeys pc) -> do
                let forced = cellId cell `S.member` pcBypass pc
                pure $ case M.lookup (cellId cell) (pcHits pc) of
                    Just (dir, m) | not forced -> Restore pc key dir m
                    _ -> Record pc key forced
        _ -> pure NoCache

{- | Run the cell from its stored values. Nothing when the restore did not go
through — the entry is discarded and the caller runs the cell normally.
-}
restoreCell ::
    App ->
    Runner ->
    PlanCache ->
    Text ->
    FilePath ->
    Manifest ->
    Cell ->
    IO (Maybe (RunResult, [CellError]))
restoreCell app runner pc key dir m cell =
    case analyseCell (cellSource cell) of
        Left why -> abandon ("the cell can no longer be restored: " <> why)
        Right binders
            | not (all ((`M.member` stored) . bName) binders) ->
                abandon "the entry does not hold every value the cell binds"
            | otherwise -> do
                let keep = "data-frame-slot" `T.isInfixOf` mStdout m
                    hit = cell{cellSource = hitSource (cellSource cell) stored keep}
                (r, errs, _) <- runRaw runner hit
                case rrError r of
                    Just err -> abandon ("restore failed: " <> T.take 300 err)
                    Nothing -> do
                        result <-
                            if keep
                                then pure (r, errs)
                                else replay runner (cellId cell) (mStdout m)
                        touchHit (pcRoot pc) key
                        broadcast app $
                            EvCellCache
                                (cellId cell)
                                "hit"
                                ( "restored from the cache instead of running ("
                                    <> seconds (mRuntimeMs m)
                                    <> " saved; stored "
                                    <> T.pack (take 16 (show (mCreatedAt m)))
                                    <> ")"
                                )
                        pure (Just result)
  where
    stored =
        M.fromList
            [(smName s, (dir </> slotFileName s, smType s)) | s <- mSlots m]
    abandon why = do
        debugLog app ("[cache] cell " <> tshow (cellId cell) <> ": " <> why)
        modifyIORef'
            (pcNotes pc)
            (M.insert (cellId cell) ("the cached entry was not used: " <> why))
        discardEntry (pcRoot pc) key
        pure Nothing

{- | After a persist cell ran cleanly: write its values and output to the cache.
Skipped, with the reason shown on the cell, when the cell cannot be cached as
written, an input changed under it, or a value has no codec.
-}
recordCell ::
    App -> Int -> PlanCache -> Text -> Bool -> Cell -> Text -> Int -> IO ()
recordCell app gen pc key replace cell rawOut runtimeMs = do
    current <- isCurrentGen app gen
    mBackend <- getHaskellSession (appSessions app)
    case mBackend of
        Just backend | current -> do
            outcome <- try (record backend)
            case outcome of
                Right (Right detail) -> note "stored" detail
                Right (Left why) -> note "skipped" why
                Left (e :: SomeException) -> note "skipped" ("storing failed: " <> tshow e)
        _ -> pure ()
  where
    cid = cellId cell
    note status detail0 = do
        earlier <-
            atomicModifyIORef' (pcNotes pc) (\m -> (M.delete cid m, M.lookup cid m))
        let detail = maybe detail0 (\e -> e <> "; ran the cell instead. " <> detail0) earlier
        debugLog app ("[cache] cell " <> tshow cid <> ": " <> status <> ": " <> detail)
        broadcast app (EvCellCache cid status detail)
    record backend = do
        (extraNow, racy) <- cellExtra app cell
        case analyseCell (cellSource cell) of
            Left why -> pure (Left ("not cached: " <> why))
            Right binders
                | Just extraNow /= M.lookup cid (pcExtras pc) ->
                    pure (Left "not cached: an input changed while the cell ran")
                | racy ->
                    pure (Left "not cached: a file it reads changed moments ago")
                | otherwise -> do
                    types <-
                        if null binders
                            then pure M.empty
                            else bindingTypes . fst <$> ST.sbRunBlock backend (typeQuery binders)
                    case [ b | b <- binders, maybe True (not . monomorphicType) (M.lookup (bName b) types)
                         ] of
                        (b : _) ->
                            pure
                                ( Left
                                    ( "not cached: `"
                                        <> bName b
                                        <> "` has no single type ("
                                        <> fromMaybe "unknown" (M.lookup (bName b) types)
                                        <> "); give it a signature"
                                    )
                                )
                        [] -> writeEntry backend binders types
    writeEntry backend binders types =
        bracketOnError (newStaging (pcRoot pc) key) abortStaging $ \st -> do
            written <-
                if null binders
                    then pure (Right [])
                    else do
                        (out, err) <- ST.sbRunBlock backend (storeStatement (stDir st) binders)
                        pure (slotsFrom binders types out err)
            case written of
                Left why -> abortStaging st >> pure (Left ("not cached: " <> why))
                Right slots -> do
                    cap <- maxBytes
                    bytes <- sum <$> mapM (getFileSize . (stDir st </>) . slotFileName) slots
                    if bytes > cap `div` 4
                        then do
                            abortStaging st
                            pure
                                (Left ("not cached: " <> megabytes bytes <> " is over a quarter of the cache"))
                        else do
                            when replace (discardEntry (pcRoot pc) key)
                            nb <- readNotebook (appNotebook app)
                            now <- getCurrentTime
                            ok <-
                                commitEntry
                                    (pcRoot pc)
                                    st
                                    Manifest
                                        { mFormat = 0
                                        , mKey = key
                                        , mNotebook = nbTitle nb
                                        , mCellId = cid
                                        , mSlots = slots
                                        , mStdout = rawOut
                                        , mRuntimeMs = runtimeMs
                                        , mBytes = 0
                                        , mCreatedAt = now
                                        , mHmac = ""
                                        }
                            pure $
                                if ok
                                    then
                                        Right ("stored " <> tshow (length slots) <> " value(s), " <> megabytes bytes)
                                    else Left "not cached: the entry could not be written"

{- | Read back the kernel's report of what it stored. Every binder must have an
@ok@ slot; a store that failed to compile means some value has no codec.
-}
slotsFrom ::
    [Binder] -> M.Map Text Text -> Text -> Text -> Either Text [SlotMeta]
slotsFrom binders types out err =
    let reported =
            M.fromList
                [ (s, (codec, status, T.unwords ty))
                | l <- T.lines out
                , Just rest <- [T.stripPrefix "<!-- SABELA-CACHE-SLOT " (T.strip l)]
                , (s : codec : status : ty) <-
                    [T.words (fromMaybe rest (T.stripSuffix " -->" rest))]
                ]
        slotFor b = case M.lookup (bSlot b) reported of
            Just (codec, "ok", ty) -> Right (SlotMeta (bSlot b) (bName b) codec ty 0 "")
            Just (_, _, _) -> Left ("`" <> bName b <> "` did not read back the same after storing")
            Nothing
                | "No instance" `T.isInfixOf` err || "CellCodec" `T.isInfixOf` err ->
                    Left
                        ( "`"
                            <> bName b
                            <> " :: "
                            <> fromMaybe "?" (M.lookup (bName b) types)
                            <> "` has no cache codec"
                        )
                | otherwise ->
                    Left ("storing `" <> bName b <> "` failed: " <> T.take 200 (T.strip err))
     in mapM slotFor binders

-- | @:type@ answers, one per binder, joined across GHCi's line wrapping.
bindingTypes :: Text -> M.Map Text Text
bindingTypes out =
    M.fromList
        [ (T.strip n, T.strip (T.unwords (T.words ty)))
        | entry <- joinWrapped (T.lines out)
        , let (n, rest) = T.breakOn " :: " entry
        , Just ty <- [T.stripPrefix " :: " rest]
        ]
  where
    joinWrapped = foldr step []
    step l acc = case acc of
        (next : more) | " " `T.isPrefixOf` next -> (l <> " " <> T.strip next) : more
        _ -> l : acc

{- | What a disposable replay can restore instead of run: for each persist cell
among the given ones whose live entry verifies, the rewritten source that binds
its stored values, and the stdout it stored (for bridge exports). Keys are the
live kernel's, so a cell is offered only when its source is the live cell's
source; anything in doubt is left out and simply runs.
-}
cachedReplaySources :: App -> [Cell] -> IO (M.Map Int (Text, Text))
cachedReplaySources app cells = do
    nb <- readNotebook (appNotebook app)
    let code = haskellCodeCells nb
        live = M.fromList [(cellId c, cellSource c) | c <- code]
        wanted =
            [ c
            | c <- cells
            , cdPersist (cacheDirective (cellSource c))
            , M.lookup (cellId c) live == Just (cellSource c)
            ]
    if null wanted
        then pure M.empty
        else do
            mSess <- getHaskellSession (appSessions app)
            forM_ mSess $ \backend ->
                forM_ (filter (wantedBy nb) lazyCacheDisplays) $ \od ->
                    void
                        ( try (ST.sbRunBlock backend (odDefs od)) ::
                            IO (Either SomeException (Text, Text))
                        )
            root <- ensureRoot app
            (keys, _, _) <- computeKeys app code
            fmap (M.fromList . concat) . forM wanted $ \c ->
                case M.lookup (cellId c) keys of
                    Nothing -> pure []
                    Just k -> do
                        found <- lookupEntry root k
                        pure $ case (found, analyseCell (cellSource c)) of
                            (Right (dir, m), Right binders)
                                | all ((`M.member` stored dir m) . bName) binders ->
                                    let keep = "data-frame-slot" `T.isInfixOf` mStdout m
                                     in [(cellId c, (hitSource (cellSource c) (stored dir m) keep, mStdout m))]
                            _ -> []
  where
    stored dir m =
        M.fromList
            [(smName s, (dir </> slotFileName s, smType s)) | s <- mSlots m]

-- | An explicit Run recomputes the cell and replaces its cache entry.
requestRecompute :: App -> Int -> IO ()
requestRecompute app cid =
    atomicModifyIORef' (ccsBypass (appCellCache app)) (\s -> (S.insert cid s, ()))

{- | Clear one cell's entry (its current key), or the whole notebook's. How
many entries went.
-}
clearCellCache :: App -> Maybe Int -> IO Int
clearCellCache app target = do
    root <- ensureRoot app
    nb <- readNotebook (appNotebook app)
    (keys, _, _) <- computeKeys app (haskellCodeCells nb)
    case target of
        -- By title, and by the keys the notebook's cells have now: entries are
        -- content-addressed, so a renamed notebook still owns (and hits) them.
        Nothing -> do
            let current = S.fromList (M.elems keys)
            clearEntries root (\m -> mNotebook m == nbTitle nb || mKey m `S.member` current)
        Just cid ->
            case M.lookup cid keys of
                Nothing -> pure 0
                Just k -> do
                    present <- isJust . either (const Nothing) Just <$> lookupEntry root k
                    discardEntry root k
                    pure (if present then 1 else 0)

-- Helpers -------------------------------------------------------------------------

ensureRoot :: App -> IO CacheRoot
ensureRoot app = do
    existing <- readIORef (ccsRoot (appCellCache app))
    case existing of
        Just r -> pure r
        Nothing -> do
            r <- openCacheRoot (envWorkDir (appEnv app))
            _ <- try (sweep r) :: IO (Either SomeException ())
            writeIORef (ccsRoot (appCellCache app)) (Just r)
            pure r

maxBytes :: IO Integer
maxBytes = do
    v <- lookupEnv "SABELA_CACHE_MAX_BYTES"
    pure (fromMaybe defaultMaxBytes (v >>= readMaybe))

silently :: App -> Text -> IO ()
silently app stmt = do
    mBackend <- getHaskellSession (appSessions app)
    case mBackend of
        Nothing -> pure ()
        Just backend -> do
            r <- try (ST.sbRunBlock backend stmt)
            case r of
                Left (e :: SomeException) -> debugLog app ("[cache] " <> tshow e)
                Right (_, err) ->
                    unless (T.null (T.strip err)) $ debugLog app ("[cache] " <> T.take 300 err)

-- | Run each action on its own thread; an exception becomes a 'Left'.
concurrently :: [IO (Either Text a)] -> IO [Either Text a]
concurrently acts = do
    vars <- forM acts $ \act -> do
        v <- newEmptyMVar
        _ <- forkIO (try act >>= putMVar v)
        pure v
    map (either (\(e :: SomeException) -> Left (tshow e)) id) <$> mapM takeMVar vars

quote :: String -> Text
quote = T.pack . show

tshow :: (Show a) => a -> Text
tshow = T.pack . show

seconds :: Int -> Text
seconds ms = T.pack (show (fromIntegral ms / 1000 :: Double)) <> "s"

megabytes :: Integer -> Text
megabytes b = T.pack (show (fromIntegral b / (1024 * 1024) :: Double)) <> " MB"
