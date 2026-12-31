{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Bringing a spawned kernel up, and reporting when it does not come up.
Everything here runs after the process exists and before it is current.
-}
module Sabela.Handlers.Lifecycle.Startup (
    startSessionWith,
    injectPrelude,
    loadSabelaPrelude,
    handleKernelCrash,
    reportKernelFailure,
    reportKernelFailureAt,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, fromException, throwIO, try)
import Control.Monad (forM_, unless, void)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Data.IORef (writeIORef)
import Sabela.Cache.State (CellCacheState (..))
import Sabela.Components.Failure (componentFailureIn)
import Sabela.Components.Overlay (componentsOff, switchComponentsOff)
import Sabela.Deps (EnvSig, blameCells)
import Sabela.Handlers.Shared
import Sabela.Model (
    KernelPhase (..),
    Notebook,
    NotebookEvent (..),
    SessionStatus (..),
 )
import Sabela.Output (displayPrelude, incompletePatternsAsErrors)
import Sabela.Output.Optional (
    OptionalDisplay (..),
    optionalDisplays,
    wantedByDeps,
 )
import Sabela.Session (
    Session,
    clearErrCallback,
    mkSessionConfig,
    readErrorBuffer,
    runBlock,
 )
import Sabela.Session.Process (
    closeSession,
    ghciBackend,
    newSessionStreaming,
 )
import Sabela.Session.Query (captureBindingsBaseline)
import qualified Sabela.SessionTypes as ST
import Sabela.State (
    App (..),
    broadcastNotebookState,
    markOptionalDisplaysLoaded,
    optionalDisplaysLoadedIn,
    preludeLoadedIn,
    readNotebook,
    recordKernelError,
    setPreludeLoaded,
 )
import Sabela.State.Environment (Environment (..))
import Sabela.State.SessionManager (
    getHaskellSession,
    installHaskellSession,
    modifyHaskellSession,
 )
import System.Timeout (Timeout)

startSessionWith :: App -> FilePath -> EnvSig -> IO Bool
startSessionWith app projDir sig = do
    debugLog app "[handler] Injecting display prelude"
    cfg <- mkSessionConfig projDir (envWorkDir (appEnv app))
    let onLine t = unless (T.null t) $ broadcast app (EvInstallLog t)
        locals = envLocalPackages (appEnv app)
    unless (null locals) $
        broadcast
            app
            (EvInstallLog (T.pack ("Local package overlays: " <> unwords locals)))
    sessResult <-
        try (newSessionStreaming cfg onLine) :: IO (Either SomeException Session)
    case sessResult of
        Left e
            | Just t <- (fromException e :: Maybe Timeout) -> throwIO t
            | otherwise -> do
                noteComponentFailure app e
                reportSessionFailure app KpBuildFailed "Session startup failed" e
        Right sess -> do
            clearErrCallback sess
            injectPrelude app sess sig

{- | If the build stopped in the workspace's components, switch them off so
the next start can do without them. Left alone when they are off already:
then the failure is something else.
-}
noteComponentFailure :: App -> SomeException -> IO ()
noteComponentFailure app e = do
    off <- componentsOff app
    case (off, componentFailureIn (T.pack (show e))) of
        (Nothing, Just (modName, message)) -> switchComponentsOff app modName message
        _ -> pure ()

{- | Report a failure where the user can act on it: the detail on its own
channel, then the state. Deliberately writes no 'cellError' — that would mark
the blamed cells settled, and the planner would stop re-running them.
-}
reportKernelFailureAt ::
    App -> KernelPhase -> SessionStatus -> Text -> [Int] -> IO ()
reportKernelFailureAt app phase status message cellIds = do
    recordKernelError app phase message cellIds
    broadcast app (EvKernelError phase message cellIds)
    broadcast app (EvSessionStatus status)

{- | As 'reportKernelFailureAt', blaming whichever cells declared the packages
the message names.
-}
reportKernelFailure :: App -> KernelPhase -> SessionStatus -> Text -> IO ()
reportKernelFailure app phase status message = do
    nb <- readNotebook (appNotebook app)
    reportKernelFailureAt app phase status message (blameCells nb message)

reportSessionFailure :: App -> KernelPhase -> Text -> SomeException -> IO Bool
reportSessionFailure app phase msg e = do
    let detail = msg <> ": " <> T.pack (show e)
    debugLog app ("[handler] " <> detail)
    reportKernelFailure app phase SReset detail
    pure False

broadcastInstallLog :: App -> Session -> IO ()
broadcastInstallLog app sess = do
    startupLog <- readErrorBuffer sess
    mapM_
        (broadcast app . EvInstallLog)
        (filter (not . T.null) (T.lines startupLog))

{- | The one place a working kernel becomes current, so it is the one place the
environment it was built from is recorded.
-}
injectPrelude :: App -> Session -> EnvSig -> IO Bool
injectPrelude app sess sig = do
    result <-
        try (runBlock sess displayPrelude) :: IO (Either SomeException (Text, Text))
    case result of
        Left e -> do
            _ <- reportSessionFailure app KpPreludeFailed "Prelude injection failed" e
            threadDelay 100000
            broadcastInstallLog app sess
            void (try (closeSession sess) :: IO (Either SomeException ()))
            pure False
        Right _ -> do
            offered <- offerOptionalDisplays app (ghciBackend sess) S.empty
            armCellDiagnostics (ghciBackend sess)
            captureBindingsBaseline sess
            installHaskellSession (appSessions app) (ghciBackend sess) sig
            setPreludeLoaded app (ST.sbSessionId (ghciBackend sess))
            markOptionalDisplaysLoaded app (ST.sbSessionId (ghciBackend sess)) offered
            -- The epoch only moves here, so this is the one place a client can
            -- learn its view was built against a kernel that no longer exists.
            broadcastNotebookState app
            broadcast app (EvSessionStatus SReady)
            pure True

{- | Puts the display prelude back into the kernel if it has left scope.
Injection costs several GHCi round trips (the prelude, each optional display
block, the diagnostics flags), so it happens once per scope epoch — see
"Sabela.Output.PreludeScope" — not before every cell.
-}
loadSabelaPrelude :: App -> IO ()
loadSabelaPrelude app = do
    mSess <- getHaskellSession (appSessions app)
    forM_ mSess $ \backend -> do
        let sid = ST.sbSessionId backend
        loaded <- preludeLoadedIn app sid
        if not loaded
            then do
                disarmCellDiagnostics backend
                result <- try (ST.sbRunBlock backend displayPrelude)
                case result of
                    Left (e :: SomeException) ->
                        handleKernelCrash
                            app
                            backend
                            ("Kernel crashed during prelude: " <> T.pack (show e))
                    Right _ -> do
                        offered <- offerOptionalDisplays app backend S.empty
                        armCellDiagnostics backend
                        setPreludeLoaded app sid
                        markOptionalDisplaysLoaded app sid offered
            else do
                already <- optionalDisplaysLoadedIn app sid
                nb <- readNotebook (appNotebook app)
                let wanted = wantedOptionalDisplays app nb already
                unless (null wanted) $ do
                    disarmCellDiagnostics backend
                    offered <- offerOptionalDisplays app backend already
                    armCellDiagnostics backend
                    markOptionalDisplaysLoaded app sid offered

disarmCellDiagnostics :: ST.SessionBackend -> IO ()
disarmCellDiagnostics backend =
    void
        ( try (ST.sbRunBlock backend ":set -Wno-error=incomplete-patterns\n") ::
            IO (Either SomeException (Text, Text))
        )

{- | Flags that judge notebook cells but not the harness code loaded before
them, so they go on last. A failure to set them must not take the kernel down.
-}
armCellDiagnostics :: ST.SessionBackend -> IO ()
armCellDiagnostics backend =
    void
        ( try (ST.sbRunBlock backend incompletePatternsAsErrors) ::
            IO (Either SomeException (Text, Text))
        )

wantedOptionalDisplays :: App -> Notebook -> S.Set Text -> [OptionalDisplay]
wantedOptionalDisplays app nb already =
    [ od
    | od <- optionalDisplays
    , wantedByDeps (envGlobalDeps (appEnv app)) nb od
    , not (S.member (odName od) already)
    ]

{- | Offers each display the notebook can take. Offered, not required: a
block names a package's own types, so a session without that package must not
be brought down by the block failing.
-}
offerOptionalDisplays ::
    App -> ST.SessionBackend -> S.Set Text -> IO (S.Set Text)
offerOptionalDisplays app backend already = do
    nb <- readNotebook (appNotebook app)
    let toOffer = wantedOptionalDisplays app nb already
    forM_ toOffer $ \od -> do
        ok <- tryDisplayBlock (odDefs od)
        case (ok, odFallback od) of
            (Right (), _) -> pure ()
            (Left _, Just fb) -> do
                fbRes <- tryDisplayBlock fb
                either (unavailable od) pure fbRes
            (Left detail, Nothing) -> unavailable od detail
    pure (S.fromList (map odName toOffer))
  where
    tryDisplayBlock defs = do
        result <- try (ST.sbRunBlock backend defs)
        pure $ case result of
            Left (e :: SomeException) -> Left (T.pack (show e))
            Right (_, err)
                | not (T.null (T.strip err)) -> Left (T.strip err)
                | otherwise -> Right ()
    unavailable od detail =
        debugLog app ("[handler] " <> odName od <> " display unavailable: " <> detail)

handleKernelCrash :: App -> ST.SessionBackend -> Text -> IO ()
handleKernelCrash app crashed msg = do
    debugLog app $ "[handler] Kernel crash detected: " <> msg
    writeIORef (ccsKernelCrashed (appCellCache app)) True
    modifyHaskellSession (appSessions app) $ \case
        Just s | ST.sbSessionId s == ST.sbSessionId crashed -> Nothing
        other -> other
    void (try (ST.sbClose crashed) :: IO (Either SomeException ()))
    reportKernelFailure app KpCrashed SCrashed msg
