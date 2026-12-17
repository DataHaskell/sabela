{-# LANGUAGE OverloadedStrings #-}

module Sabela.Handlers (
    ReactiveNotebook (..),
    setupReactive,
    dispatchCommand,
    applyRunMode,
    flushDraftEntries,
    cellRunnable,
    initGlobalEnv,
    initPreinstalledPackages,
    installAndRestart,
    clearAllOutputs,
    ReplSupport (..),
    buildTimeSupportDir,
    setupReplProject,
    resolveLocalPackages,
    editRequiresRun,
    updateCellSource,
    killAllSessions,
    shutdownAllSessions,
    killSessionAsync,
    module Sabela.Handlers.Shared,
) where

import Control.Concurrent (forkIO)
import Control.Monad (forM_, void)
import Data.IORef (readIORef)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import Sabela.Core.Command (
    NotebookCommand (..),
    RuntimeEffect (..),
    cellRunnable,
    editRequiresRun,
    stepNotebook,
    updateCellSource,
 )
import Sabela.Deps (collectMetadataFromContent)
import Sabela.Handlers.Lifecycle (
    installAndRestart,
    killAllSessions,
    killSessionAsync,
    resolveLocalPackages,
    setupReplProject,
    shutdownAllSessions,
 )
import Sabela.Handlers.Plan (
    dispatchByLang,
    executeAffected,
    executeFullRestart,
    executeRestartOnly,
    executeRunAll,
    executeSingleCell,
    isSessionUpToDate,
 )
import Sabela.Handlers.Shared
import Sabela.Model (
    Notebook (..),
    RunMode (..),
 )
import Sabela.Reactivity (
    RestartMode (..),
    clearCellResult,
 )
import Sabela.Session.Project (ReplSupport (..), buildTimeSupportDir)
import Sabela.State (
    App (..),
    broadcastNotebook,
    broadcastNotebookState,
    getRunMode,
    isAppBuilding,
    setRunMode,
 )
import Sabela.State.NotebookStore (atomicEditNotebook, readNotebook)
import ScriptHs.Parser (CabalMeta (..))
import System.Directory (doesFileExist)

initGlobalEnv :: FilePath -> IO (Set Text)
initGlobalEnv path = do
    exists <- doesFileExist path
    if not exists
        then pure S.empty
        else do
            content <- TIO.readFile path
            pure (S.fromList (metaDeps (collectMetadataFromContent content)))

initPreinstalledPackages :: FilePath -> [String] -> IO (Set Text)
initPreinstalledPackages _ [] = pure S.empty
initPreinstalledPackages _ pkgs = pure (S.fromList (map T.pack pkgs))

{- | Switch run mode. Flipping back to reactive drains whatever deferral
accumulated, so no stale set silently survives the mode change.
-}
applyRunMode :: App -> ReactiveNotebook -> RunMode -> IO ()
applyRunMode app _rn mode =
    dispatchCommand app False True (CmdSetRunMode mode)

-- | Atomically apply a batch of dirty editor drafts without triggering runs.
flushDraftEntries :: App -> [(Int, Text)] -> IO ()
flushDraftEntries _ [] = pure ()
flushDraftEntries app drafts =
    dispatchCommand app False True (CmdUpdateDrafts drafts)

data ReactiveNotebook = ReactiveNotebook
    { rnCellEdit :: Int -> Text -> IO ()
    , rnRunCell :: Int -> IO ()
    , rnRunCellForced :: Int -> IO ()
    , rnRunAll :: IO ()
    , rnRestart :: RestartMode -> IO ()
    , rnWidgetCell :: Int -> IO ()
    }

setupReactive :: App -> IO ReactiveNotebook
setupReactive app =
    pure $
        ReactiveNotebook
            { rnCellEdit = handleCellEdit app
            , rnRunCell = handleRunCell app
            , rnRunCellForced = handleRunCellForced app
            , rnRunAll = handleRunAll app
            , rnRestart = handleRestart app
            , rnWidgetCell = handleWidgetCell app
            }

-- | Imperative shell: runs pure 'stepNotebook' and executes its effects.
dispatchCommand :: App -> Bool -> Bool -> NotebookCommand -> IO ()
dispatchCommand app building envReady cmd = do
    mode <- getRunMode app
    case cmd of
        CmdSetRunMode nextMode -> setRunMode app nextMode
        _ -> pure ()
    effects <-
        atomicEditNotebook
            (appNotebook app)
            (stepNotebook building envReady mode cmd)
    forM_ effects (runRuntimeEffect app)

runRuntimeEffect :: App -> RuntimeEffect -> IO ()
runRuntimeEffect app eff = case eff of
    EffBroadcast ev -> broadcast app ev
    EffBroadcastNotebook -> broadcastNotebook app
    EffBroadcastNotebookState -> broadcastNotebookState app
    EffRunAffected cid lang -> do
        gen <- bumpGeneration app
        dispatchByLang app gen cid lang (executeAffected app gen cid)
    EffRunSingle cid lang -> do
        gen <- bumpGeneration app
        dispatchByLang app gen cid lang (executeSingleCell app gen cid)
    EffRunAll -> do
        gen <- bumpGeneration app
        void $ forkIO $ executeRunAll app gen
    EffRestartKernel rMode -> do
        gen <- bumpGeneration app
        void . forkIO $ case rMode of
            RestartRunAll -> executeFullRestart app gen
            _ -> executeRestartOnly app gen

handleCellEdit :: App -> Int -> Text -> IO ()
handleCellEdit app cid src = do
    debugLog app $ "[handler] handleCellEdit: cell " <> T.pack (show cid)
    dispatchCommand app False True (CmdEditCell cid src)

handleWidgetCell :: App -> Int -> IO ()
handleWidgetCell app cid = do
    debugLog app $ "[handler] handleWidgetCell: cell " <> T.pack (show cid)
    dispatchCommand app False True (CmdWidgetChange cid)

handleRunCell :: App -> Int -> IO ()
handleRunCell = handleRunCellWith False

handleRunCellForced :: App -> Int -> IO ()
handleRunCellForced = handleRunCellWith True

handleRunCellWith :: Bool -> App -> Int -> IO ()
handleRunCellWith force app cid = do
    debugLog app $ "[handler] handleRunCell: cell " <> T.pack (show cid)
    dispatchCommand app False True (CmdRunCell force cid)

handleRunAll :: App -> IO ()
handleRunAll app = do
    debugLog app "[handler] handleRunAll"
    nb <- readNotebook (appNotebook app)
    building <- isAppBuilding app
    ready <- isSessionUpToDate app nb
    dispatchCommand app building ready CmdRunAll

handleRestart :: App -> RestartMode -> IO ()
handleRestart app mode = do
    debugLog app $ "[handler] handleRestart: " <> T.pack (show mode)
    onReset <- readIORef (appOnReset app)
    onReset (mode == RestartClear)
    dispatchCommand app False True (CmdRestart mode)

{- | Reset kills every session, so afterwards no kernel holds anything and every
code cell must come back invalidated rather than clean.
-}
clearAllOutputs :: Notebook -> Notebook
clearAllOutputs nb = nb{nbCells = map clearCellResult (nbCells nb)}
