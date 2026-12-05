module Test.DisposablesSpec (spec) where

import Control.Concurrent (
    forkIO,
    newEmptyMVar,
    putMVar,
    takeMVar,
    threadDelay,
 )
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import System.Timeout (timeout)

import Sabela.Session.Disposables
import Test.Hspec

{- | A stand-in for a disposable session: the work blocks until the session is
closed, as a replay blocks on a GHCi process until that process dies.
-}
blockingSession :: IO (IO (), IO ())
blockingSession = do
    closed <- newEmptyMVar
    pure (putMVar closed (), takeMVar closed)

spec :: Spec
spec = describe "disposable session registry" $ do
    it "a session that finishes on its own is not reported stopped" $ do
        reg <- newDisposables
        r <- guardDisposable reg (Just 5000000) (pure ()) (pure (42 :: Int))
        r `shouldBe` (42, Nothing)
        disposablesInFlight reg `shouldReturn` 0

    it "the budget closes a session that runs too long" $ do
        reg <- newDisposables
        (close, work) <- blockingSession
        r <- timeout 5000000 (guardDisposable reg (Just 50000) close work)
        r `shouldBe` Just ((), Just (StoppedByBudget 50000))
        disposablesInFlight reg `shouldReturn` 0

    it "cancel closes every session in flight, and only once each" $ do
        reg <- newDisposables
        closes <- newIORef (0 :: Int)
        done <- newEmptyMVar
        (close, work) <- blockingSession
        let countedClose = atomicModifyIORef' closes (\n -> (n + 1, ())) >> close
        _ <- forkIO (guardDisposable reg Nothing countedClose work >>= putMVar done)
        waitFor ((== 1) <$> disposablesInFlight reg)
        cancelDisposables reg `shouldReturn` 1
        _ <- cancelDisposables reg
        r <- timeout 5000000 (takeMVar done)
        r `shouldBe` Just ((), Just StoppedByCancel)
        readIORef closes `shouldReturn` 1
        disposablesInFlight reg `shouldReturn` 0

    it "cancel with nothing in flight does nothing" $ do
        reg <- newDisposables
        cancelDisposables reg `shouldReturn` 0
  where
    waitFor cond = do
        ok <- cond
        if ok then pure () else threadDelay 1000 >> waitFor cond
