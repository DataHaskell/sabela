{-# LANGUAGE OverloadedStrings #-}

-- | Monotonic stage-level startup timings for TTI and TTFP diagnostics.
module Sabela.Session.StartupMetrics (
    StartupMetrics (..),
    emptyMetrics,
    formatMetrics,
    timedMs,
) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)

data StartupMetrics = StartupMetrics
    { smPlanMs :: !Int
    , smUnpinnedRetry :: !Bool
    , smCasHydrateMs :: !Int
    , smCasL1Hits :: !Int
    , smCasL2Hits :: !Int
    , smCasMisses :: !Int
    , smCabalBuildMs :: !Int
    , smFastReplUsed :: !Bool
    , smGhciSpawnMs :: !Int
    , smPreludeMs :: !Int
    }
    deriving (Eq, Show)

emptyMetrics :: StartupMetrics
emptyMetrics =
    StartupMetrics
        { smPlanMs = 0
        , smUnpinnedRetry = False
        , smCasHydrateMs = 0
        , smCasL1Hits = 0
        , smCasL2Hits = 0
        , smCasMisses = 0
        , smCabalBuildMs = 0
        , smFastReplUsed = False
        , smGhciSpawnMs = 0
        , smPreludeMs = 0
        }

formatMetrics :: StartupMetrics -> Text
formatMetrics m =
    T.concat
        [ "[startup-metrics] plan="
        , tshow (smPlanMs m)
        , "ms"
        , if smUnpinnedRetry m then " (unpinned-retry)" else ""
        , " cas="
        , tshow (smCasHydrateMs m)
        , "ms (l1="
        , tshow (smCasL1Hits m)
        , ",l2="
        , tshow (smCasL2Hits m)
        , ",miss="
        , tshow (smCasMisses m)
        , ") build="
        , tshow (smCabalBuildMs m)
        , "ms spawn="
        , tshow (smGhciSpawnMs m)
        , "ms ("
        , if smFastReplUsed m then "fast-repl" else "cabal-repl"
        , ") prelude="
        , tshow (smPreludeMs m)
        , "ms total="
        , tshow totalMs
        , "ms"
        ]
  where
    totalMs =
        smPlanMs m
            + smCasHydrateMs m
            + smCabalBuildMs m
            + smGhciSpawnMs m
            + smPreludeMs m
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show

timedMs :: IO a -> IO (Int, a)
timedMs act = do
    t0 <- getMonotonicTime
    res <- act
    t1 <- getMonotonicTime
    pure (round ((t1 - t0) * 1000), res)
