{-# LANGUAGE OverloadedStrings #-}

module Sabela.State.App (
    App (..),
    loadedModules,
    setLoadedModules,
    forgetLoadedModules,
    preludeLoadedIn,
    setPreludeLoaded,
    optionalDisplaysLoadedIn,
    markOptionalDisplaysLoaded,
    forgetPrelude,
    setBuilding,
    withBuilding,
    recordKernelError,
    isAppBuilding,
    appBuildingSinceNs,
    readAppCompiledModules,
    getRunMode,
    setRunMode,
    getAIStore,
    setAIStore,
    broadcastNotebook,
    broadcastNotebookState,
    notebookState,
    kernelStatusValue,
    resolveCliHandleStore,
    registerOnReset,
    registerOriginsHook,
) where

import Control.Concurrent.MVar (
    MVar,
    modifyMVar,
    modifyMVar_,
    readMVar,
 )
import Control.Exception (bracket_)
import Data.Aeson (Value, object, (.=))
import Data.IORef (IORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import Data.Unique (Unique)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Client (Manager)

import Sabela.AI.Handles (HandleStore, newHandleStore)
import Sabela.AI.KernelState (kernelStateJSON, kernelStateOf)
import Sabela.AI.Store (AIStore)
import Sabela.AI.TypeOrigin (OriginId)
import Sabela.Cache.State (CellCacheState)
import Sabela.Components.Failure (ComponentsOff)
import Sabela.History.Store (HistoryStore)
import Sabela.Model (
    Cell (..),
    KernelPhase,
    Notebook (..),
    NotebookEvent (..),
    RunMode (..),
    cellDirty,
    kernelPhaseTag,
    notebookToSpine,
    runModeTag,
 )
import Sabela.Session.Disposables (Disposables)
import qualified Sabela.SessionTypes as ST
import Sabela.State.BridgeStore
import Sabela.State.DependencyTracker
import Sabela.State.Environment
import Sabela.State.EventBus
import Sabela.State.KernelSlot (
    KernelAction (..),
    KernelRuntime (..),
    LastKernelError (..),
    LiveKernelMeta (..),
    applyKernelAction,
    isKernelBuilding,
    kernelBuildingSince,
    liveCompiledModules,
    liveOptionalDisplays,
    livePreludeLoaded,
    readKernelRuntime,
 )
import Sabela.State.NotebookStore
import Sabela.State.SessionManager
import Sabela.State.WidgetStore

data App = App
    { appEnv :: Environment
    , appNotebook :: NotebookStore
    , appEvents :: EventBus
    , appSessions :: SessionManager
    , appDeps :: DependencyTracker
    , appWidgets :: WidgetStore
    , appBridge :: BridgeStore
    , appCellCache :: CellCacheState
    , appAI :: MVar (Maybe AIStore)
    , appHttpMgr :: Maybe Manager
    , appAiToken :: Maybe Text
    , appCliSessions :: MVar (M.Map Text HandleStore)
    , appRunMode :: IORef RunMode
    , appAINumCtx :: IORef Int
    , appAIToolLimit :: IORef Int
    , appDisposables :: Disposables
    {- ^ Disposable sessions in flight (a try, a compile check), so an
    interrupt can stop them.
    -}
    , appHistory :: HistoryStore
    -- ^ The notebook's steps, kept under the workspace's @.sabela/history@.
    , appComponentsOff :: IORef (Maybe ComponentsOff)
    {- ^ Set while the workspace's components do not build and the kernel
    runs without them.
    -}
    , appOnReset :: IORef (Bool -> IO ())
    {- ^ Registered by the AI layer so kernel restarts clean up turns without
    runtime importing AI modules.
    -}
    , appOriginsHook :: IORef ([Text] -> Text -> IO [(OriginId, Text)])
    -- ^ Registered by the AI layer to enrich cell errors with facade origins.
    }

{- | Which modules a given kernel has loaded. Keyed by the kernel, so a replaced
kernel has none without anyone remembering to say so: a fresh process cannot
have loaded anything, and the record simply stops matching.
-}
loadedModules :: App -> Unique -> IO (M.Map Text Text)
loadedModules app kernel =
    liveCompiledModules kernel <$> readKernelRuntime (smKernel (appSessions app))

setLoadedModules :: App -> Unique -> M.Map Text Text -> IO ()
setLoadedModules app kernel mods =
    applyKernelAction
        (smKernel (appSessions app))
        (ActSetCompiledModules kernel mods)

{- | Forget what a kernel had loaded, for when a @:load@ failed and left the
namespace in a state we can no longer describe.
-}
forgetLoadedModules :: App -> IO ()
forgetLoadedModules app =
    applyKernelAction (smKernel (appSessions app)) ActForgetCompiledModules

{- | Whether a kernel still has the display prelude in scope. Keyed by the
kernel like 'loadedModules', so a replacement kernel never inherits the claim.
-}
preludeLoadedIn :: App -> Unique -> IO Bool
preludeLoadedIn app kernel =
    livePreludeLoaded kernel <$> readKernelRuntime (smKernel (appSessions app))

setPreludeLoaded :: App -> Unique -> IO ()
setPreludeLoaded app kernel =
    applyKernelAction (smKernel (appSessions app)) (ActSetPreludeLoaded kernel)

optionalDisplaysLoadedIn :: App -> Unique -> IO (S.Set Text)
optionalDisplaysLoadedIn app kernel =
    liveOptionalDisplays kernel <$> readKernelRuntime (smKernel (appSessions app))

markOptionalDisplaysLoaded :: App -> Unique -> S.Set Text -> IO ()
markOptionalDisplaysLoaded app kernel names =
    applyKernelAction (smKernel (appSessions app)) (ActMarkOptionalDisplays kernel names)

{- | The prelude may have left scope (a @:load@, or a cell that reset the
module context), so the next cell must put it back first.
-}
forgetPrelude :: App -> IO ()
forgetPrelude app =
    applyKernelAction (smKernel (appSessions app)) ActForgetPrelude

setBuilding :: App -> Bool -> IO ()
setBuilding app True = do
    t <- getMonotonicTimeNSec
    applyKernelAction (smKernel (appSessions app)) (ActStartBuild t)
setBuilding app False =
    applyKernelAction (smKernel (appSessions app)) ActFinishBuild

isAppBuilding :: App -> IO Bool
isAppBuilding app =
    isKernelBuilding <$> readKernelRuntime (smKernel (appSessions app))

appBuildingSinceNs :: App -> IO (Maybe Word64)
appBuildingSinceNs app =
    kernelBuildingSince <$> readKernelRuntime (smKernel (appSessions app))

readAppCompiledModules :: App -> IO (Maybe (Unique, M.Map Text Text))
readAppCompiledModules app = do
    kr <- readKernelRuntime (smKernel (appSessions app))
    pure $ case krLive kr of
        Just m
            | not (M.null (lkmCompiledModules m)) ->
                Just (lkmSessionId m, lkmCompiledModules m)
        _ -> Nothing

withBuilding :: App -> IO a -> IO a
withBuilding app = bracket_ (setBuilding app True) (setBuilding app False)

recordKernelError :: App -> KernelPhase -> Text -> [Int] -> IO ()
recordKernelError app phase msg cellIds =
    applyKernelAction
        (smKernel (appSessions app))
        (ActRecordKernelError (LastKernelError phase msg cellIds))

getRunMode :: App -> IO RunMode
getRunMode = readIORef . appRunMode

setRunMode :: App -> RunMode -> IO ()
setRunMode app = writeIORef (appRunMode app)

getAIStore :: App -> IO (Maybe AIStore)
getAIStore = readMVar . appAI

setAIStore :: App -> Maybe AIStore -> IO ()
setAIStore app val = modifyMVar_ (appAI app) (const (pure val))

broadcastNotebook :: App -> IO ()
broadcastNotebook app = do
    nb <- readNotebook (appNotebook app)
    let (title, spines) = notebookToSpine nb
    broadcast (appEvents app) (EvNotebookSpine title spines)

-- | Canonical JSON snapshot of kernel state, shared by @GET /api/kernel@ and SSE.
kernelStatusValue :: App -> IO Value
kernelStatusValue app = do
    (mSess, gen, mSince) <- readKernelSnapshot (appSessions app)
    mLastErr <- krLastError <$> readKernelRuntime (smKernel (appSessions app))
    busy <- maybe (pure False) ST.sbBusy mSess
    ebGen <- readIORef (ebGeneration (appEvents app))
    now <- getMonotonicTimeNSec
    mode <- getRunMode app
    let compiling = isJust mSince
        buildingMs = (\t0 -> (now - t0) `div` 1000000) <$> mSince
        kstate = kernelStateOf (isJust mSess) gen busy compiling
    pure $
        object $
            [ "state" .= kernelStateJSON kstate
            , "ksGen" .= gen
            , "ebGeneration" .= ebGen
            , "runMode" .= runModeTag mode
            ]
                ++ ["buildingMs" .= ms | Just ms <- [buildingMs]]
                ++ [ "lastError"
                        .= object
                            [ "phase" .= kernelPhaseTag (lkePhase err)
                            , "message" .= lkeMessage err
                            , "cellIds" .= lkeCellIds err
                            ]
                   | Just err <- [mLastErr]
                   ]

{- | Which cells are out of date, and against which kernel. Level-triggered and
narrow on purpose: a client that missed events gets the whole answer without a
full-notebook broadcast, which would re-render over whatever the user is typing.
-}
notebookState :: App -> IO NotebookEvent
notebookState app = do
    nb <- readNotebook (appNotebook app)
    epoch <- currentKernelEpoch (appSessions app)
    pure (EvNotebookState epoch [cellId c | c <- nbCells nb, cellDirty c])

broadcastNotebookState :: App -> IO ()
broadcastNotebookState app = notebookState app >>= broadcast (appEvents app)

resolveCliHandleStore :: App -> Text -> IO HandleStore
resolveCliHandleStore app sid = modifyMVar (appCliSessions app) $ \m ->
    case M.lookup sid m of
        Just hs -> pure (m, hs)
        Nothing -> do
            hs <- newHandleStore
            pure (M.insert sid hs m, hs)

registerOnReset :: App -> (Bool -> IO ()) -> IO ()
registerOnReset app = writeIORef (appOnReset app)

registerOriginsHook :: App -> ([Text] -> Text -> IO [(OriginId, Text)]) -> IO ()
registerOriginsHook app = writeIORef (appOriginsHook app)
