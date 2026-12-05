{- | The disposable sessions in flight (a @try@, or the compile check behind an
insert), each with the action that stops it.

A disposable trial replays the whole notebook in a fresh GHCi before it runs
its candidate. On a notebook with heavy cells that replay can take as long as
the notebook itself, and while it runs it holds the kernel admission lock, so
every write waits on it. Nothing outside the trial could reach it: the
caller's cancel does not stop the server-side handler, and @interrupt@ only
signals the live kernel. Registering the session here gives two ways out:

* 'cancelDisposables' stops every one of them (what @interrupt@ calls), and
* a run budget stops one that has run too long.

Stopping a session closes it, which kills its process group: whatever the
replay was waiting on fails, the replay ends, and the lock is released by the
normal unwinding of the trial.
-}
module Sabela.Session.Disposables (
    Disposables,
    StopReason (..),
    newDisposables,
    guardDisposable,
    cancelDisposables,
    disposablesInFlight,
) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket_, finally)
import Control.Monad (forM, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import Data.Unique (Unique, newUnique)

newtype Disposables = Disposables (IORef (M.Map Unique (IO ())))

-- | Why a guarded session was stopped before it finished on its own.
data StopReason
    = -- | 'cancelDisposables' was called (an @interrupt@).
      StoppedByCancel
    | -- | It ran past its budget, in microseconds.
      StoppedByBudget Int
    deriving (Eq, Show)

newDisposables :: IO Disposables
newDisposables = Disposables <$> newIORef M.empty

{- | Run @act@, the work of one disposable session, so that it can be stopped
from outside. @close@ stops the session; it is called at most once, by
whichever of 'cancelDisposables' or the budget comes first. The result says
whether the session was stopped, so the caller can report that rather than
whatever failure the dead session produced.
-}
guardDisposable ::
    Disposables -> Maybe Int -> IO () -> IO a -> IO (a, Maybe StopReason)
guardDisposable (Disposables reg) mBudgetUs close act = do
    key <- newUnique
    why <- newIORef Nothing
    let stop reason = do
            first <-
                atomicModifyIORef' why $ \w -> case w of
                    Nothing -> (Just reason, True)
                    Just _ -> (w, False)
            when first close
    bracket_
        (atomicModifyIORef' reg (\m -> (M.insert key (stop StoppedByCancel) m, ())))
        (atomicModifyIORef' reg (\m -> (M.delete key m, ())))
        $ do
            watchdog <-
                forM mBudgetUs $ \us ->
                    forkIO (threadDelay us >> stop (StoppedByBudget us))
            r <- act `finally` mapM_ killThread watchdog
            reason <- readIORef why
            pure (r, reason)

{- | Stop every disposable session in flight; returns how many there were.
The stops run on their own threads, so the caller does not wait on a process
that is slow to die.
-}
cancelDisposables :: Disposables -> IO Int
cancelDisposables (Disposables reg) = do
    stops <- M.elems <$> readIORef reg
    mapM_ forkIO stops
    pure (length stops)

disposablesInFlight :: Disposables -> IO Int
disposablesInFlight (Disposables reg) = M.size <$> readIORef reg
