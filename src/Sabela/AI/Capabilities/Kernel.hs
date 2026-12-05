{-# LANGUAGE OverloadedStrings #-}

module Sabela.AI.Capabilities.Kernel (
    kernelStatusValue,
    execKernelStatus,
    execSetRunMode,
    execRunPending,
    execInterrupt,
    execKernelRestart,
    interruptOutcome,
    restartOutcome,
    execAwaitIdle,
    execExportNotebook,
    haskellKernelBusy,
    haskellKernelOccupied,
    kernelStateBefore,
    awaitIdleBudgetUs,
    awaitTag,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (void, when)
import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair)
import Data.IORef (readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)

import Sabela.AI.Capabilities.Edit.Ack (settledWritesField)
import Sabela.AI.Capabilities.KernelHealth (
    awaitIdleBudgetUsOf,
    cellOwner,
    noteSettled,
    resourceField,
    runningHolder,
 )
import Sabela.AI.KernelState (KernelState, kernelStateJSON, kernelStateOf)
import Sabela.AI.KernelVocab (
    Holding (..),
    LockOwner (..),
    ownerLabel,
    tagIdle,
    tagKernelDead,
    tagSettled,
    tagTimedOut,
 )
import Sabela.AI.Store (AIStore (..))
import Sabela.AI.Types (ToolOutcome (..), errOutcome, okOutcome, toolOutcomeValue)
import Sabela.Api (RunModeUpdate (..), errorJson)
import Sabela.Handlers (ReactiveNotebook (..), applyRunMode)
import Sabela.Model
import Sabela.Reactivity (RestartMode (..))
import Sabela.Session.Disposables (cancelDisposables)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..), getRunMode)
import Sabela.State.EventBus (
    AwaitResult (..),
    EventBus (..),
    awaitExecutionDoneCounting,
 )
import Sabela.State.NotebookStore (readNotebook)
import Sabela.State.SessionManager (currentKernelEpoch, getHaskellSession)

haskellKernelBusy :: App -> IO Bool
haskellKernelBusy app =
    getHaskellSession (appSessions app) >>= maybe (pure False) ST.sbBusy

haskellKernelOccupied :: App -> IO Bool
haskellKernelOccupied app = do
    busy <- haskellKernelBusy app
    building <- readIORef (appBuilding app)
    pure (busy || building)

execKernelStatus :: App -> IO ToolOutcome
execKernelStatus app = okOutcome <$> kernelStatusValue app

execSetRunMode :: App -> ReactiveNotebook -> Value -> IO ToolOutcome
execSetRunMode app rn input = case fromJSON input of
    Error _ ->
        pure (errOutcome (errorJson "mode must be \"reactive\" or \"deferred\""))
    Success (RunModeUpdate mode) -> do
        applyRunMode app rn mode
        pending <- pendingCellIds app
        pure
            ( okOutcome
                (object ["mode" .= runModeTag mode, "pending" .= pending])
            )

{- | Start one drain of every stale cell and return which ids it covers; the
caller awaits idle for the results, the same contract as execute_cell.
-}
execRunPending :: App -> ReactiveNotebook -> IO ToolOutcome
execRunPending app rn = do
    pending <- pendingCellIds app
    rnRunAll rn
    pure (okOutcome (object ["pending" .= pending]))

pendingCellIds :: App -> IO [Int]
pendingCellIds app = do
    nb <- readNotebook (appNotebook app)
    pure [cellId c | c <- nbCells nb, cellDirty c]

{- | The kernel's state as a value. Shared with @GET \/api\/kernel@ so the
browser and the agent are told the same thing by the same code.
-}
kernelStatusValue :: App -> IO Value
kernelStatusValue app = do
    mSess <- getHaskellSession (appSessions app)
    busy <- maybe (pure False) ST.sbBusy mSess
    gen <- currentKernelEpoch (appSessions app)
    ebGen <- readIORef (ebGeneration (appEvents app))
    mSince <- readIORef (appBuildingSince app)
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

kernelStateBefore :: App -> IO (KernelState, Int)
kernelStateBefore app = do
    mSess <- getHaskellSession (appSessions app)
    busy <- maybe (pure False) ST.sbBusy mSess
    gen <- currentKernelEpoch (appSessions app)
    compiling <- readIORef (appBuilding app)
    ebGen <- readIORef (ebGeneration (appEvents app))
    pure (kernelStateOf (isJust mSess) gen busy compiling, ebGen)

execInterrupt :: App -> AIStore -> IO ToolOutcome
execInterrupt app store = do
    mSess <- getHaskellSession (appSessions app)
    maybe (pure ()) ST.sbInterrupt mSess
    -- A try or compile check runs in a disposable session of its own, which
    -- signalling the live kernel does not reach; it is closed instead.
    cancelled <- cancelDisposables (appDisposables app)
    withCancelled cancelled . interruptOutcome
        <$> awaitRelease app store controlGraceRounds

withCancelled :: Int -> ToolOutcome -> ToolOutcome
withCancelled 0 out = out
withCancelled n out = case out of
    ToolOk (Object o) -> ToolOk (Object (KM.insert "cancelledDisposables" (toJSON n) o))
    other -> other

interruptOutcome :: Maybe Holding -> ToolOutcome
interruptOutcome still = okOutcome $ object $ case still of
    Nothing -> ["interrupted" .= True]
    Just (Holding owner ms) ->
        [ "interrupted" .= False
        , "holder" .= ownerLabel owner
        , "elapsedMs" .= ms
        , "detail"
            .= ( "the interrupt did not release the lock; "
                    <> ownerLabel owner
                    <> " still holds it. A dependency install cannot be \
                       \interrupted — wait for it, or kernel_restart."
               )
        ]

{- | Whoever holds the kernel admission lock (a tool call that needs the
kernel), so an interrupt does not report the lock free while a trial holds it.
-}
admissionHolder :: App -> AIStore -> IO (Maybe Holding)
admissionHolder app store = do
    held <- readIORef (aiAdmissionHolder store)
    case held of
        Nothing -> pure Nothing
        Just (cid, t0) -> do
            now <- getMonotonicTimeNSec
            owner <- cellOwner app cid
            pure (Just (Holding owner (fromIntegral ((now - t0) `div` 1000000))))

awaitRelease :: App -> AIStore -> Int -> IO (Maybe Holding)
awaitRelease app store = go
  where
    go n = do
        occupied <- haskellKernelOccupied app
        written <- runningHolder app store
        admitted <- admissionHolder app store
        let holder = maybe admitted Just written
        if not (occupied || isJust holder)
            then pure Nothing
            else
                if n <= 0
                    then pure (holderOr occupied holder)
                    else threadDelay controlGraceDelayUs >> go (n - 1)
    holderOr True Nothing = Just (Holding (OwnedByOp "a run you did not start") 0)
    holderOr _ h = h

controlGraceRounds :: Int
controlGraceRounds = 20

controlGraceDelayUs :: Int
controlGraceDelayUs = 100000

execKernelRestart :: App -> ReactiveNotebook -> IO ToolOutcome
execKernelRestart app rn = do
    before <- currentKernelEpoch (appSessions app)
    void (forkIO (rnRestart rn RestartOnly))
    restartOutcome <$> awaitKernelBack app before restartGraceRounds

restartOutcome :: Bool -> ToolOutcome
restartOutcome alive =
    okOutcome $
        object $
            ["restartInitiated" .= True, "restarted" .= alive]
                <> ["detail" .= restartFailedDetail | not alive]

restartFailedDetail :: Text
restartFailedDetail =
    "the kernel did not come back within the restart window and is still \
    \cold; this is an infrastructure fault, not something to retry blindly."

{- | A new kernel, not merely a kernel: the old one is still installed while the
restart is queued, so checking for any session reported success before the
restart had begun, and reported it even when the restart never happened.
-}
awaitKernelBack :: App -> Int -> Int -> IO Bool
awaitKernelBack app before = go
  where
    go n = do
        alive <- haskellKernelAlive app
        epoch <- currentKernelEpoch (appSessions app)
        if alive && epoch > before
            then pure True
            else
                if n <= 0
                    then pure False
                    else threadDelay controlGraceDelayUs >> go (n - 1)

-- | Three minutes of 100 ms rounds: a fresh kernel loads the notebook's packages.
restartGraceRounds :: Int
restartGraceRounds = 1800

awaitIdleBudgetUs :: Int
awaitIdleBudgetUs = 45000000

execAwaitIdle :: App -> AIStore -> IO ToolOutcome
execAwaitIdle app store = do
    occupied <- haskellKernelOccupied app
    holder <- runningHolder app store
    if not (occupied || isJust holder)
        then finishAwait tagIdle []
        else do
            budgetUs <- awaitIdleBudgetUsOf awaitIdleBudgetUs
            (res, seen) <-
                awaitExecutionDoneCounting
                    (appEvents app)
                    budgetUs
                    (haskellKernelAlive app)
            resource <-
                if res == AwaitTimedOut
                    then resourceField app store seen
                    else pure []
            finishAwait (awaitTag res) resource
  where
    finishAwait tag extra = do
        when (tag == tagIdle || tag == tagSettled) (noteSettled app store)
        writes <- settledWritesField store
        status <- awaitIdleState app
        awaitResult tag status (writes <> extra)

haskellKernelAlive :: App -> IO Bool
haskellKernelAlive app = isJust <$> getHaskellSession (appSessions app)

awaitTag :: AwaitResult -> Text
awaitTag AwaitSettled = tagSettled
awaitTag AwaitKernelDead = tagKernelDead
awaitTag AwaitTimedOut = tagTimedOut

awaitResult :: Text -> Value -> [Pair] -> IO ToolOutcome
awaitResult tag status writes =
    pure $ okOutcome $ object (["waited" .= tag, "status" .= status] <> writes)

awaitIdleState :: App -> IO Value
awaitIdleState app = toolOutcomeValue <$> execKernelStatus app

execExportNotebook :: App -> Value -> IO ToolOutcome
execExportNotebook app _input = do
    nb <- readNotebook (appNotebook app)
    let cells = zipWith cellJson [1 :: Int ..] (nbCells nb)
    pure $ okOutcome $ object ["title" .= nbTitle nb, "cells" .= cells]
  where
    cellJson pos c =
        object
            [ "id" .= cellId c
            , "position" .= pos
            , "type" .= cellType c
            , "lang" .= cellLang c
            , "source" .= cellSource c
            ]
