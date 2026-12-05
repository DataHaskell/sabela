{-# LANGUAGE OverloadedStrings #-}

{- | Verdicts for compile-only candidates, remembered for the life of the
server. Whether a candidate compiles is a function of the environment, the
notebook it is compiled against, the bridge and widget values replayed with
it, and the candidate itself; when none of those has changed, the answer is the
one already computed. A model stuck resubmitting the same candidate gets it
back at once instead of paying for another disposable session.
-}
module Sabela.Session.Materialize.GateMemo (
    GateMemoKey,
    gateMemoKey,
    memoised,
    memoisable,
) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.IO.Unsafe (unsafePerformIO)

import Sabela.Model (Cell (..), Notebook (..))
import Sabela.Session.Materialize.Candidate (CandidateSpec (..), ReplayMode (..))
import Sabela.Session.MaterializeSnapshot (MaterializeSnapshot (..))
import Sabela.Session.MaterializeStage (DisposableResult (..), DisposableVerdict (..))

newtype GateMemoKey = GateMemoKey Text
    deriving (Eq, Ord, Show)

memo :: IORef (M.Map GateMemoKey DisposableResult)
memo = unsafePerformIO (newIORef M.empty)
{-# NOINLINE memo #-}

-- | Bounded so a long session cannot grow it without limit.
memoCapacity :: Int
memoCapacity = 256

{- | Only a candidate that is compiled and never run has a verdict that is a
pure function of its inputs; a trial that evaluates can time out or race.
-}
memoisable :: CandidateSpec -> Bool
memoisable spec =
    candidateReplay spec == ReplayCompileOnly
        && candidateExpression spec == Nothing

{- | Everything the verdict depends on. The whole notebook is keyed, not just
the prefix replayed, because which optional displays the session is offered is
read from all of it; a key that misses on an unrelated edit only costs time.
-}
gateMemoKey :: Text -> MaterializeSnapshot -> CandidateSpec -> GateMemoKey
gateMemoKey envKey snapshot spec =
    GateMemoKey (sha256 (T.pack (show material)))
  where
    material =
        ( envKey
        , [(cellId c, cellSource c, cellError c) | c <- nbCells (msNotebook snapshot)]
        , M.toList (msBridgeValues snapshot)
        , M.toList (M.map M.toList (msWidgetValues snapshot))
        , spec
        )

sha256 :: Text -> Text
sha256 t = T.pack (show (hash (TE.encodeUtf8 t) :: Digest SHA256))

{- | Answer from the memo, or run and remember. Only settled verdicts are kept:
a session that was unavailable or timed out says nothing about the candidate.
-}
memoised :: GateMemoKey -> IO DisposableResult -> IO DisposableResult
memoised key run = do
    hit <- M.lookup key <$> readIORef memo
    case hit of
        Just result -> pure result
        Nothing -> do
            result <- run
            if settled (disposableVerdict result)
                then atomicModifyIORef' memo (\m -> (insertBounded m result, ()))
                else pure ()
            pure result
  where
    insertBounded m result
        | M.size m >= memoCapacity = M.singleton key result
        | otherwise = M.insert key result m
    settled v = v == DisposableOk || v == DisposableCompileError
