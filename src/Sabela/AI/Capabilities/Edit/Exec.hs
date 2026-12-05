{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

module Sabela.AI.Capabilities.Edit.Exec (
    executeCell,
    abortCancelled,
    abortSuperseded,
    abortTimedOut,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, readTChan)
import Data.IORef (readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime, getCurrentTime)
import System.Timeout (timeout)

import Sabela.AI.Types
import Sabela.Anthropic.Types (CancelToken, isCancelled)
import Sabela.Handlers (ReactiveNotebook (..))
import Sabela.Model
import qualified Sabela.SessionTypes as ST
import Sabela.State

executeCell ::
    App ->
    ReactiveNotebook ->
    Int ->
    CancelToken ->
    IO (Either Text ExecutionResult)
executeCell app rn cid cancelTok = do
    reqTime <- getCurrentTime
    resultVar <- newEmptyMVar
    listenerThread <- forkIO $ do
        chan <- subscribeBroadcast (appEvents app)
        let loop = do
                ev <- atomically $ readTChan chan
                case ev of
                    EvCellResult rid outputs err errs warns
                        | rid == cid ->
                            putMVar resultVar (ExecutionResult outputs err errs warns)
                    _ -> loop
        loop
    rnRunCellForced rn cid
    mResult <- awaitWhileWorking app (takeMVar resultVar)
    killThread listenerThread
    cancelled <- isCancelled cancelTok
    stale <- requestStale app reqTime
    if
        | cancelled -> pure (Left abortCancelled)
        | stale -> pure (Left abortSuperseded)
        | otherwise -> case mResult of
            Nothing -> pure (Left abortTimedOut)
            Just r -> pure (Right r)

{- | Wait for the cell's result for as long as the kernel is still working on
it. A fixed window reported a long cell as timed out while it was still
running, and the write it belonged to then settled on a failure the cell never
had. The kernel's own execution timeout is what bounds a run; this gives up
only once the kernel has gone quiet without answering.
-}
awaitWhileWorking :: App -> IO a -> IO (Maybe a)
awaitWhileWorking app act = go
  where
    go = do
        r <- timeout resultSliceUs act
        case r of
            Just x -> pure (Just x)
            Nothing -> do
                working <- kernelWorking app
                if working then go else pure Nothing

resultSliceUs :: Int
resultSliceUs = 130000000

kernelWorking :: App -> IO Bool
kernelWorking app = do
    building <- readIORef (appBuilding app)
    holder <- lifecycleHolder (appSessions app)
    busy <- getHaskellSession (appSessions app) >>= maybe (pure False) ST.sbBusy
    pure (building || isJust holder || busy)

abortCancelled, abortSuperseded, abortTimedOut :: Text
abortCancelled = "Cancelled"
abortSuperseded = "Request superseded by a kernel interrupt"
abortTimedOut = "Cell execution timed out"

requestStale :: App -> UTCTime -> IO Bool
requestStale app reqTime =
    getHaskellSession (appSessions app)
        >>= maybe (pure False) (`ST.sbRequestStale` reqTime)
