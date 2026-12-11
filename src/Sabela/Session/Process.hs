{-# LANGUAGE OverloadedStrings #-}

module Sabela.Session.Process (
    newSession,
    newSessionStreaming,
    resetSession,
    closeSession,
    ghciBackend,
    firstSessionGen,
    bumpSessionGen,
    ghciArgs,
    rtsGhcOptions,
    ghciProcessSpec,
    buildSessionState,
    buildSessionStateGen,
    mkSessionNonce,
    initializeGhci,
    startupErrorMessage,
    startupOutputFailure,
    clearGhciPrompt,
    sendQuit,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newMVar)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (SomeException, try)
import Control.Monad (void, when)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Sabela.Session (
    Session (..),
    SessionConfig (..),
    getMarker,
    interruptIfBusy,
    isBusy,
    isRequestStale,
    markerText,
    placeMarker,
    readErrorBuffer,
    readSessionGen,
    runBlock,
    runBlockStreaming,
    sendRaw,
    sessLines,
    sessProc,
    sessStdin,
 )
import Sabela.Session.Drain (DrainResult (..), drainUntilMarker)
import Sabela.Session.FastRepl (
    buildDirectSpecFromPlan,
    invalidateFastReplCache,
    tryCachedDirectSpec,
 )
import Sabela.Session.ParentPoller (spawnParentPoller)
import Sabela.Session.Proc (
    ProcSession (..),
    destroySession,
    withSpawnedSession,
 )
import Sabela.Session.Process.Invocation (
    ghciArgs,
    ghciProcessSpec,
    rtsGhcOptions,
 )
import Sabela.Session.StartupMetrics (
    StartupMetrics (..),
    emptyMetrics,
    formatMetrics,
    timedMs,
 )
import Sabela.Session.StoreCas (
    HydrateResult (..),
    prepareProjectDeps,
    readCasConfig,
 )
import Sabela.Session.Query (
    evalPureLive,
    queryBindings,
    queryBrowse,
    queryComplete,
    queryDoc,
    queryHoleFits,
    queryInfo,
    queryKind,
    queryType,
 )
import Sabela.Session.Reader (errLoop)
import Sabela.Session.Workspace (clearBuildDirty, markBuildDirty)
import qualified Sabela.SessionTypes as ST
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose, hFlush, hPutStrLn)
import System.Process (CreateProcess, waitForProcess)
import System.Timeout (timeout)

newSession :: SessionConfig -> IO Session
newSession cfg = newSessionStreaming cfg (\_ -> pure ())

newSessionStreaming :: SessionConfig -> (Text -> IO ()) -> IO Session
newSessionStreaming = newSessionGen firstSessionGen

newSessionGen :: Int -> SessionConfig -> (Text -> IO ()) -> IO Session
newSessionGen gen cfg onStartupLine = do
    markBuildDirty (scProjectDir cfg)
    mCachedDirect <- tryCachedDirectSpec cfg
    case mCachedDirect of
        Just directSpec -> do
            r <- try (spawnAndInit gen cfg directSpec onStartupLine) :: IO (Either SomeException (Int, Session))
            case r of
                Right (spawnMs, sess) -> do
                    emitMetrics
                        onStartupLine
                        emptyMetrics{smFastReplUsed = True, smGhciSpawnMs = spawnMs}
                    pure sess
                Left _ -> do
                    invalidateFastReplCache (scProjectDir cfg)
                    spawnWithCasAndFallback gen cfg onStartupLine
        Nothing -> spawnWithCasAndFallback gen cfg onStartupLine

spawnWithCasAndFallback :: Int -> SessionConfig -> (Text -> IO ()) -> IO Session
spawnWithCasAndFallback gen cfg onStartupLine = do
    cas <- readCasConfig
    hr <- prepareProjectDeps cas cfg onStartupLine
    mDirect <- case (hrStoreCompilerDir hr, hrPlan hr) of
        (Just storeCompDir, Just plan) -> buildDirectSpecFromPlan cfg storeCompDir plan
        _ -> pure Nothing
    case mDirect of
        Just directSpec -> do
            r <- try (spawnAndInit gen cfg directSpec onStartupLine) :: IO (Either SomeException (Int, Session))
            case r of
                Right (spawnMs, sess) -> do
                    emitMetrics
                        onStartupLine
                        (hrMetrics hr){smFastReplUsed = True, smGhciSpawnMs = spawnMs}
                    pure sess
                Left _ -> do
                    invalidateFastReplCache (scProjectDir cfg)
                    spec <- ghciProcessSpec cfg
                    (spawnMs, sess) <- spawnAndInit gen cfg spec onStartupLine
                    emitMetrics
                        onStartupLine
                        (hrMetrics hr){smFastReplUsed = False, smGhciSpawnMs = spawnMs}
                    pure sess
        Nothing -> do
            spec <- ghciProcessSpec cfg
            (spawnMs, sess) <- spawnAndInit gen cfg spec onStartupLine
            emitMetrics
                onStartupLine
                (hrMetrics hr){smFastReplUsed = False, smGhciSpawnMs = spawnMs}
            pure sess

spawnAndInit :: Int -> SessionConfig -> CreateProcess -> (Text -> IO ()) -> IO (Int, Session)
spawnAndInit gen cfg spec onStartupLine =
    timedMs $
        withSpawnedSession spec $ \ps -> do
            sess <- buildSessionStateGen gen cfg ps onStartupLine
            initializeGhci sess onStartupLine
            clearBuildDirty (scProjectDir cfg)
            mapM_ spawnParentPoller (psPgid ps)
            pure sess

emitMetrics :: (Text -> IO ()) -> StartupMetrics -> IO ()
emitMetrics onStartupLine m = do
    mLog <- lookupEnv "SABELA_METRICS_LOG"
    case mLog of
        Just "1" -> onStartupLine (formatMetrics m)
        _ -> pure ()

firstSessionGen :: Int
firstSessionGen = 1

bumpSessionGen :: Session -> IO Int
bumpSessionGen sess =
    atomicModifyIORef' (sessionGen sess) (\g -> (g + 1, g + 1))

buildSessionState ::
    SessionConfig ->
    ProcSession ->
    (Text -> IO ()) ->
    IO Session
buildSessionState = buildSessionStateGen firstSessionGen

buildSessionStateGen ::
    Int ->
    SessionConfig ->
    ProcSession ->
    (Text -> IO ()) ->
    IO Session
buildSessionStateGen genTag cfg ps onStderrLine = do
    lock <- newMVar ()
    queryLock <- newMVar ()
    errBuf <- newIORef []
    counter <- newIORef 0
    cbRef <- newIORef onStderrLine
    nonce <- mkSessionNonce
    lastInt <- newIORef Nothing
    gen <- newIORef genTag
    baseline <- newIORef []
    owner <- newTVarIO Nothing
    _ <- forkIO $ errLoop (psStderr ps) errBuf cbRef
    pure
        Session
            { sessProcSess = ps
            , sessLock = lock
            , sessQueryLock = queryLock
            , sessLockOwner = owner
            , sessErrBuf = errBuf
            , sessCounter = counter
            , sessConfig = cfg
            , sessErrCallback = cbRef
            , sessNonce = nonce
            , sessLastInterruptTime = lastInt
            , sessionGen = gen
            , sessBaselineBindings = baseline
            }

mkSessionNonce :: IO Int
mkSessionNonce = do
    t <- getPOSIXTime
    let ps = round (t * 1e12) :: Integer
    pure (fromIntegral (ps `mod` 900000000000 + 100000000000))

initializeGhci :: Session -> (Text -> IO ()) -> IO ()
initializeGhci sess onLine = do
    clearGhciPrompt sess
    forceUtf8Output sess
    sendRaw sess (":cd " ++ scWorkDir (sessConfig sess))
    mk <- getMarker sess
    placeMarker sess mk
    r <- drainUntilMarker (sessLines sess) (markerText mk) onLine
    case r of
        DrainOk out -> do
            when (hasStartupLoadFailure out) (threadDelay startupErrSettleUs)
            detail <- readErrorBuffer sess
            case startupOutputFailure out detail of
                Just msg -> ioError (userError (T.unpack msg))
                Nothing -> pure ()
        DrainEof _ -> do
            threadDelay startupErrSettleUs
            detail <- readErrorBuffer sess
            ioError (userError (startupErrorMessage detail))

{- | Detect a fatal startup error when GHCi still reached the marker prompt
(e.g. a missing file or failed module load printed before the prompt).
-}
startupOutputFailure :: Text -> Text -> Maybe Text
startupOutputFailure out detail
    | hasStartupLoadFailure out || hasStartupStderrError detail =
        Just $
            if T.null (T.strip detail)
                then T.strip out
                else T.strip detail
    | otherwise = Nothing

hasStartupLoadFailure :: Text -> Bool
hasStartupLoadFailure =
    any (("failed," `T.isPrefixOf`) . T.toLower . T.stripStart) . T.lines

hasStartupStderrError :: Text -> Bool
hasStartupStderrError = any isErrLine . T.lines
  where
    isErrLine raw =
        let l = T.toLower (T.stripStart raw)
         in any (`T.isPrefixOf` l) errPrefixes
                || any (`T.isInfixOf` l) errInfixes
                || ("cabal:" `T.isInfixOf` l && "cannot find" `T.isInfixOf` l)
    errPrefixes =
        [ "error: [cabal-"
        , "error: cabal:"
        , "*** exception:"
        ]
    errInfixes =
        [ "can't find file:"
        , "could not find module"
        , ": error:"
        , "\"severity\":\"error\""
        ]

startupErrorMessage :: Text -> String
startupErrorMessage detail
    | T.null (T.strip detail) = base
    | otherwise = base ++ ":\n" ++ T.unpack (T.strip detail)
  where
    base = "GHCi exited during startup"

startupErrSettleUs :: Int
startupErrSettleUs = 200000

clearGhciPrompt :: Session -> IO ()
clearGhciPrompt sess = mapM_ (sendRaw sess) [":set prompt \"\"", ":set prompt-cont \"\""]

forceUtf8Output :: Session -> IO ()
forceUtf8Output sess =
    let
        setUtf8 d = "System.IO.hSetEncoding System.IO." ++ d ++ " System.IO.utf8"
     in
        mapM_ (sendRaw sess . setUtf8) ["stdout", "stderr"]

resetSession :: Session -> IO Session
resetSession sess = do
    prevGen <- readSessionGen sess
    closeSession sess
    newSessionGen (prevGen + 1) (sessConfig sess) (\_ -> pure ())

{- | Only a kernel that answered @:quit@ and exited /successfully/ leaves
artefacts worth keeping. Promptness is not enough: a SIGKILLed process is reaped
just as fast, and would clear the very marker its death is meant to set.
-}
closeSession :: Session -> IO ()
closeSession sess = do
    _ <- timeout quitWriteGraceUs (sendQuit (sessStdin sess))
    exited <- timeout quitGraceUs (waitForProcess (sessProc sess))
    when (exited == Just ExitSuccess) $
        clearBuildDirty (scProjectDir (sessConfig sess))
    destroySession (sessProcSess sess)

quitGraceUs, quitWriteGraceUs :: Int
quitGraceUs = 2000000
quitWriteGraceUs = 1000000

sendQuit :: Handle -> IO ()
sendQuit h =
    void
        ( try (hPutStrLn h ":quit" >> hFlush h >> hClose h) ::
            IO (Either SomeException ())
        )

ghciBackend :: Session -> ST.SessionBackend
ghciBackend sess =
    ST.SessionBackend
        { ST.sbSessionId = psId (sessProcSess sess)
        , ST.sbJsonDiagnostics = scJsonDiagnostics (sessConfig sess)
        , ST.sbRunBlock = runBlock sess
        , ST.sbRunBlockStreaming = runBlockStreaming sess
        , ST.sbClose = closeSession sess
        , ST.sbReset = ghciBackend <$> resetSession sess
        , ST.sbInterrupt = interruptIfBusy sess
        , ST.sbBusy = isBusy sess
        , ST.sbSessionGen = readSessionGen sess
        , ST.sbRequestStale = isRequestStale sess
        , ST.sbQueryComplete = queryComplete sess
        , ST.sbQueryType = queryType sess
        , ST.sbQueryInfo = queryInfo sess
        , ST.sbQueryKind = queryKind sess
        , ST.sbQueryBrowse = queryBrowse sess
        , ST.sbQueryDoc = queryDoc sess
        , ST.sbQueryHoleFits = queryHoleFits sess
        , ST.sbQueryBindings = queryBindings sess
        , ST.sbEvalPureLive = evalPureLive sess
        }
