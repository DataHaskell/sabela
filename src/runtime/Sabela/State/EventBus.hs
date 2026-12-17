{-# LANGUAGE BangPatterns #-}

module Sabela.State.EventBus (
    EventBus (..),
    newEventBus,
    broadcast,
    bumpGeneration,
    isCurrentGen,
    whenCurrentGen,
    subscribeBroadcast,
    withSubscription,
    AwaitResult (..),
    awaitExecutionDone,
    awaitExecutionDoneCounting,
    debugLog,
) where

import Control.Concurrent.STM (
    STM,
    TChan,
    TVar,
    atomically,
    isEmptyTChan,
    modifyTVar',
    newTChan,
    newTVar,
    newTVarIO,
    readTChan,
    readTVar,
    tryReadTChan,
    writeTChan,
    writeTVar,
 )
import Control.Exception (bracket)
import Control.Monad (filterM, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Sabela.Model (NotebookEvent (..))
import Sabela.State.Environment (Environment (..))
import System.IO (stderr)
import System.Timeout (timeout)

data Subscriber = Subscriber
    { subChan :: !(TChan NotebookEvent)
    , subState :: !(TVar (Int, Int))
    }

data EventBus = EventBus
    { ebSubscribers :: !(TVar [Subscriber])
    , ebGeneration :: IORef Int
    }

maxSubscriberEvents, maxStalledDrops :: Int
maxSubscriberEvents = 512
maxStalledDrops = 2048

newEventBus :: IO EventBus
newEventBus = EventBus <$> newTVarIO [] <*> newIORef 0

-- | Deliver to each subscriber, dropping oldest when full and evicting wedged ones.
broadcast :: EventBus -> NotebookEvent -> IO ()
broadcast eb ev = atomically $ do
    subs <- readTVar (ebSubscribers eb)
    alive <- filterM (deliver ev) subs
    when (length alive /= length subs) $
        writeTVar (ebSubscribers eb) alive

deliver :: NotebookEvent -> Subscriber -> STM Bool
deliver ev sub = do
    empty <- isEmptyTChan (subChan sub)
    if empty
        then do
            writeTChan (subChan sub) ev
            writeTVar (subState sub) (1, 0)
            pure True
        else do
            (!depth, !drops) <- readTVar (subState sub)
            if depth >= maxSubscriberEvents
                then
                    if drops >= maxStalledDrops
                        then pure False
                        else do
                            _ <- tryReadTChan (subChan sub)
                            writeTChan (subChan sub) ev
                            writeTVar (subState sub) (depth, drops + 1)
                            pure True
                else do
                    writeTChan (subChan sub) ev
                    writeTVar (subState sub) (depth + 1, drops)
                    pure True

bumpGeneration :: EventBus -> IO Int
bumpGeneration eb =
    atomicModifyIORef' (ebGeneration eb) (\g -> let g' = g + 1 in (g', g'))

isCurrentGen :: EventBus -> Int -> IO Bool
isCurrentGen eb gen = (== gen) <$> readIORef (ebGeneration eb)

whenCurrentGen :: EventBus -> Int -> IO () -> IO ()
whenCurrentGen eb gen action = do
    still <- isCurrentGen eb gen
    when still action

subscribeSub :: EventBus -> IO Subscriber
subscribeSub eb = atomically $ do
    sub <- Subscriber <$> newTChan <*> newTVar (0, 0)
    modifyTVar' (ebSubscribers eb) (sub :)
    pure sub

unsubscribeSub :: EventBus -> Subscriber -> IO ()
unsubscribeSub eb sub =
    atomically $
        modifyTVar' (ebSubscribers eb) (filter ((/= subState sub) . subState))

readSub :: Subscriber -> STM NotebookEvent
readSub sub = do
    ev <- readTChan (subChan sub)
    (!depth, _) <- readTVar (subState sub)
    writeTVar (subState sub) (max 0 (depth - 1), 0)
    pure ev

-- | Subscribe for the duration of an IO action, cleaning up on exit or exception.
withSubscription :: EventBus -> (STM NotebookEvent -> IO a) -> IO a
withSubscription eb k =
    bracket (subscribeSub eb) (unsubscribeSub eb) (k . readSub)

subscribeBroadcast :: EventBus -> IO (TChan NotebookEvent)
subscribeBroadcast eb = subChan <$> subscribeSub eb

data AwaitResult
    = AwaitSettled
    | AwaitKernelDead
    | AwaitTimedOut
    deriving (Eq, Show)

awaitExecutionDone :: EventBus -> Int -> IO Bool -> IO AwaitResult
awaitExecutionDone eb budgetUs kernelAlive =
    fst <$> awaitExecutionDoneCounting eb budgetUs kernelAlive

awaitExecutionDoneCounting ::
    EventBus -> Int -> IO Bool -> IO (AwaitResult, Int)
awaitExecutionDoneCounting eb budgetUs kernelAlive =
    withSubscription eb $ \nextEv -> do
        now <- getMonotonicTimeNSec
        loop nextEv 0 (now + fromIntegral (max 0 budgetUs) * 1000)
  where
    sliceUs = max 1 (min budgetUs 200000)
    loop nextEv !seen deadline = do
        alive <- kernelAlive
        if not alive
            then pure (AwaitKernelDead, seen)
            else do
                remaining <- remainingUs deadline
                if remaining <= 0
                    then pure (AwaitTimedOut, seen)
                    else do
                        mEv <-
                            timeout
                                (min sliceUs remaining)
                                (atomically nextEv)
                        case mEv of
                            Just EvExecutionDone -> pure (AwaitSettled, seen + 1)
                            Just _ -> loop nextEv (seen + 1) deadline
                            Nothing -> loop nextEv seen deadline

remainingUs :: Word64 -> IO Int
remainingUs deadline = do
    now <- getMonotonicTimeNSec
    pure $ if now >= deadline then 0 else fromIntegral ((deadline - now) `div` 1000)

debugLog :: Environment -> Text -> IO ()
debugLog env msg = when (envDebugLog env) $ TIO.hPutStrLn stderr msg
