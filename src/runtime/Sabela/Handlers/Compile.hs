{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Sabela.Handlers.Compile (
    moduleReloadPending,
    CompileOutcome (..),
    runCompilePhase,
    compiledDependents,
) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory, (</>))

import Sabela.Compiled (CompilePlan (..), moduleFilePath)
import Sabela.Errors (parseCompiledErrors)
import Sabela.Errors.Json (parseJsonCompiled)
import Sabela.Errors.Verify (
    VerifyReport (..),
    VerifyViolation,
    parseVerifyDiagnostics,
    renderVerifyBannerHtml,
    renderVerifyViolationsHtml,
    verifyToCellErrors,
 )
import Sabela.Handlers.Lifecycle (handleKernelCrash)
import Sabela.Handlers.Shared
import Sabela.Model (
    Cell (..),
    CellError (..),
    MimeType (MimeHtml, MimePlain),
    Notebook (..),
    NotebookEvent (..),
    OutputItem (..),
 )
import Sabela.Parse.Change (significantCodeChange)
import qualified Sabela.SessionTypes as ST
import Sabela.State (
    App (..),
    forgetLoadedModules,
    forgetPrelude,
    loadedModules,
    setLoadedModules,
    withBuilding,
 )
import Sabela.State.Environment (Environment (..))
import Sabela.State.SessionManager (getHaskellSession)
import qualified Sabela.Topo as Topo

data CompileOutcome
    = CompileNoSession
    | CompileNoChange
    | CompileReloaded
    | CompileFailed
    deriving (Eq, Show)

runCompilePhase :: App -> Int -> CompilePlan -> [Cell] -> IO CompileOutcome
runCompilePhase app gen cplan affectedCells = do
    mSess <- getHaskellSession (appSessions app)
    case mSess of
        Nothing -> do
            forM_ affectedCells $ \c ->
                broadcastCellError app (cellId c) "No GHCi session"
            pure CompileNoSession
        Just backend -> do
            forM_ affectedCells $ \c ->
                broadcast app (EvCellCompiling (cellId c))
            loaded <- loadedModules app (ST.sbSessionId backend)
            let (changed, orphans) = moduleDiff loaded cplan
            if M.null changed && S.null orphans
                then do
                    broadcastCompiled app gen affectedCells Nothing Nothing
                    pure CompileNoChange
                else compileChanged app gen backend cplan affectedCells changed orphans

{- | What a @:load@ would change: modules whose source moved, plus orphans the
kernel still holds. Shared with the planner, which needs the same answer
/before/ running to know the interpreted namespace is about to be wiped.
Comment-and-layout drift is not a move: the kernel holds the same code.
-}
moduleDiff ::
    M.Map Text Text -> CompilePlan -> (M.Map Text Text, S.Set Text)
moduleDiff loaded cplan =
    ( M.differenceWith keepChanged (cpModules cplan) loaded
    , M.keysSet loaded `S.difference` M.keysSet (cpModules cplan)
    )
  where
    keepChanged new old =
        if significantCodeChange old new then Just new else Nothing

-- | Will the next compile @:load@, and so wipe every interpreted binding?
moduleReloadPending :: M.Map Text Text -> CompilePlan -> Bool
moduleReloadPending loaded cplan =
    let (changed, orphans) = moduleDiff loaded cplan
     in not (M.null changed) || not (S.null orphans)

compileChanged ::
    App ->
    Int ->
    ST.SessionBackend ->
    CompilePlan ->
    [Cell] ->
    M.Map Text Text ->
    S.Set Text ->
    IO CompileOutcome
compileChanged app gen backend cplan affectedCells changed orphans = withBuilding app $ do
    let projDir = envReplProjectDir (appEnv app)
    forM_ (M.toList changed) $ \(name, src) -> do
        let path = projDir </> moduleFilePath name
        createDirectoryIfMissing True (takeDirectory path)
        TIO.writeFile path src
    forM_ (S.toList orphans) $ \name ->
        removeQuiet (projDir </> moduleFilePath name)
    onLine <- mkCompileStreamCallback app affectedCells
    t0 <- getMonotonicTime
    let loadCmd =
            T.unwords $
                ":load"
                    : [ T.pack (show (projDir </> moduleFilePath m))
                      | m <- M.keys (cpModules cplan)
                      ]
    result <- try (ST.sbRunBlockStreaming backend loadCmd onLine)
    -- A @:load@ drops every interactive binding, the display prelude with them.
    forgetPrelude app
    t1 <- getMonotonicTime
    case result of
        Left (e :: SomeException) -> do
            handleKernelCrash app backend ("Kernel crashed: " <> T.pack (show e))
            forgetLoadedModules app
            pure CompileFailed
        Right (rawOut, rawErr) -> do
            let vReport = parseVerifyDiagnostics (rawOut <> "\n" <> rawErr)
                (vPerCell, vLoose, vPerViol, vLooseViol) = verifyToCellErrors vReport
                (ghcPerCell, ghcLoose)
                    | ST.sbJsonDiagnostics backend = parseJsonCompiled rawErr
                    | otherwise = parseCompiledErrors rawErr
                perCell = M.unionWith (++) vPerCell ghcPerCell
                loose = if null (vrViolations vReport) then ghcLoose else vLoose
                failed =
                    "Failed," `T.isInfixOf` rawOut
                        || not (null (vrViolations vReport))
                        || not (M.null perCell)
                        || not (null loose)
            if failed
                then do
                    broadcastCompileErrors app gen affectedCells perCell loose vPerViol vLooseViol
                    forgetLoadedModules app
                    pure CompileFailed
                else do
                    importModules backend (M.keys (cpModules cplan))
                    setLoadedModules app (ST.sbSessionId backend) (cpModules cplan)
                    broadcastCompiled app gen affectedCells (Just (t1 - t0)) (Just vReport)
                    pure CompileReloaded

importModules :: ST.SessionBackend -> [Text] -> IO ()
importModules backend current =
    unless (null current) $
        ignoring (ST.sbRunBlock backend (T.unlines ["import " <> m | m <- current]))
  where
    ignoring act = void (try act :: IO (Either SomeException (Text, Text)))

removeQuiet :: FilePath -> IO ()
removeQuiet p = void (try (removeFile p) :: IO (Either SomeException ()))

mkCompileStreamCallback :: App -> [Cell] -> IO (Text -> IO ())
mkCompileStreamCallback app cells =
    pure $ \line ->
        unless (T.null (T.strip line)) $
            forM_ cells $ \c ->
                broadcast app (EvCellPartialOutput (cellId c) line)

broadcastCompiled :: App -> Int -> [Cell] -> Maybe Double -> Maybe VerifyReport -> IO ()
broadcastCompiled app gen cells mElapsed mVReport = do
    let msg = case mElapsed of
            Just secs ->
                "compiled ✓ (native -O2, "
                    <> T.pack (show (fromIntegral (round (secs * 10) :: Int) / 10 :: Double))
                    <> "s)"
            Nothing -> "compiled ✓ (cached)"
        bannerOut = case mVReport >>= \r -> renderVerifyBannerHtml (vrVerified r) (vrWarnings r) of
            Just html -> [OutputItem MimeHtml html]
            Nothing -> []
        outs = OutputItem MimePlain msg : bannerOut
    forM_ cells $ \c ->
        whenCurrentGen app gen $
            updateAndBroadcast
                app
                (\nb -> nb{nbCells = map (applyCompiled (cellId c) outs Nothing) (nbCells nb)})
                (EvCellResult (cellId c) outs Nothing [] [])

broadcastCompileErrors ::
    App ->
    Int ->
    [Cell] ->
    M.Map Int [CellError] ->
    [CellError] ->
    M.Map Int [VerifyViolation] ->
    [VerifyViolation] ->
    IO ()
broadcastCompileErrors app gen cells perCell loose perViol looseViol = do
    let looseText = T.intercalate "\n" (map ceMessage loose)
    forM_ cells $ \c -> do
        let cid = cellId c
            errs = M.findWithDefault [] cid perCell
            viols = case M.findWithDefault [] cid perViol of
                [] -> looseViol
                vs -> vs
            violOuts =
                [ OutputItem MimeHtml (renderVerifyViolationsHtml viols)
                | not (null viols)
                ]
            msg = case errs of
                [] ->
                    if T.null looseText
                        then "compilation failed in another compiled cell"
                        else looseText
                _ -> T.intercalate "\n\n" (map ceMessage errs)
        whenCurrentGen app gen $
            updateAndBroadcast
                app
                (\nb -> nb{nbCells = map (applyCompiled cid violOuts (Just msg)) (nbCells nb)})
                (EvCellResult cid violOuts (Just msg) errs [])

applyCompiled :: Int -> [OutputItem] -> Maybe Text -> Cell -> Cell
applyCompiled cid outs err c
    | cellId c == cid = c{cellOutputs = outs, cellError = err, cellDirty = False}
    | otherwise = c

compiledDependents :: CompilePlan -> M.Map Text Int -> [Cell] -> S.Set Int
compiledDependents cplan defMap allCode =
    let deps = Topo.buildDepGraph defMap allCode
        roots = M.keysSet (cpCellModule cplan)
     in Topo.reachableFrom roots (Topo.reverseDeps deps) `S.difference` roots
