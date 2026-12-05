{-# LANGUAGE OverloadedStrings #-}

{- | Live materialization contract. These tests build against the developer's
real global cabal store by design (trials share it since the notebook-envs
change), so first runs on a fresh machine pay real compiles once.
-}
module Test.MaterializeSpec (spec) where

import Control.Exception (bracket_)
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTimeNSec)
import ScriptHs.Parser (CabalMeta (..))
import System.Directory (doesFileExist)
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

import Sabela.AI.Capabilities.Edit.CompileGate (compileGateSpec)
import Sabela.Deps (EnvSig (..))
import Sabela.Model (Cell (..), Notebook (..))
import Sabela.Reactivity (computeFullExecutionPlan, haskellCodeCells)
import Sabela.Server (newApp)
import Sabela.Session.Materialize
import Sabela.Session.Project (buildTimeSupportDir)
import Sabela.Session.TryCache (tryCacheRoot)
import Sabela.State (App (..), Environment (..))
import Sabela.State.BridgeStore (setBridgeValue)
import qualified Sabela.State.EventBus as EventBus
import Sabela.State.NotebookStore (modifyNotebook, readNotebook)
import Sabela.State.SessionManager (getHaskellSession, haskellEnvOf)
import Sabela.State.WidgetStore (setWidget)
import Test.CellFixture (mkCell)
import Test.Materialize.Helpers (
    hasCompleteMarker,
    listCacheBuckets,
    newPackageCandidate,
    nsToSeconds,
    packagesCandidate,
    requireCompleted,
    requireLiveIntegration,
    requireSnapshot,
    scratchDirectories,
 )

{- | The dependencies the running kernel actually has, read from the environment
recorded against it at spawn.
-}
liveDeps :: App -> IO (Set.Set T.Text)
liveDeps app = maybe Set.empty (esDeps . snd) <$> haskellEnvOf (appSessions app)

-- | A file a bucket HIT must preserve: a miss resets the project tree.
plantWitness :: FilePath -> FilePath -> IO FilePath
plantWitness root bucket = do
    let w = root </> bucket </> "project" </> "hit-witness.txt"
    writeFile w "planted between runs"
    pure w

spec :: Spec
spec = describe "disposable notebook materialization" $ do
    it "merges complete notebook, candidate, and global project metadata" $ do
        let notebook =
                Notebook
                    "materialize"
                    [ mkCell
                        1
                        ( T.unlines
                            [ "-- cabal: build-depends: text"
                            , "-- cabal: default-extensions: LambdaCase"
                            , "-- cabal: ghc-options: -Wno-unused-imports"
                            , "-- cabal: packages: ./notebook-pkg"
                            , "notebookValue = 1"
                            ]
                        )
                    ]
            candidate =
                CandidateSpec
                    { candidateMetadataSource =
                        T.unlines
                            [ "-- cabal: build-depends: containers bytestring"
                            , "-- cabal: default-extensions: TypeApplications"
                            , "-- cabal: ghc-options: -O0"
                            , "-- cabal: packages: ./candidate-pkg"
                            , "notebookValue"
                            ]
                    , candidateSetup = ""
                    , candidateExpression = Just "notebookValue"
                    , candidateReplacesCellId = Nothing
                    , candidateDeliberate = False
                    , candidateReplay = ReplayExecuting
                    }
            meta = candidateProjectMeta (Set.singleton "aeson") notebook candidate
        metaDeps meta `shouldMatchList` ["aeson", "bytestring", "containers", "text"]
        metaExts meta
            `shouldSatisfy` (\exts -> all (`elem` exts) ["LambdaCase", "TypeApplications"])
        metaGhcOptions meta `shouldBe` ["-Wno-unused-imports", "-O0"]
        metaPackages meta `shouldMatchList` ["./notebook-pkg", "./candidate-pkg"]

    it "skips a red prefix cell from replay, disclosing it with its own reason" $ do
        let green1 = mkCell 1 "seed = (40 :: Int)"
            red =
                (mkCell 2 "broken = notInScope")
                    { cellError = Just "  Variable   not in scope: notInScope  "
                    }
            green2 = mkCell 3 "answer = seed + 2"
            (skipped, toReplay) = partitionReplayCells [green1, red, green2]
        map cellId toReplay `shouldBe` [1, 3]
        map skippedCellId skipped `shouldBe` [2]
        map skippedReason skipped `shouldBe` ["Variable not in scope: notInScope"]

    it "reports an unfaithful notebook plan before starting a scratch process" $ do
        let notebook =
                Notebook
                    "duplicate"
                    [ mkCell 1 "answer = 41"
                    , mkCell 2 "answer = 42"
                    ]
            plan = computeFullExecutionPlan (haskellCodeCells notebook) notebook
        case materializationPlanFailure plan of
            Nothing -> expectationFailure "expected duplicate-definition failure"
            Just failure -> do
                failureStage failure `shouldBe` StagePlan
                failureCellId failure `shouldBe` Just 2
                failureMessage failure `shouldSatisfy` T.isInfixOf "answer"

    it "invalidates the pinned context when any source store or generation changes" $
        withSystemTempDirectory "sabela-materialize-snapshot" $ \workDir -> do
            app <- newApp workDir Set.empty Nothing Nothing []
            initial <- requireSnapshot app
            snapshotStillCurrent app initial `shouldReturn` Right ()

            modifyNotebook (appNotebook app) (\nb -> nb{nbTitle = "changed"})
            snapshotStillCurrent app initial >>= (`shouldSatisfy` isLeft)

            afterNotebook <- requireSnapshot app
            setBridgeValue (appBridge app) "dataset" "v1"
            snapshotStillCurrent app afterNotebook >>= (`shouldSatisfy` isLeft)

            afterBridge <- requireSnapshot app
            setWidget (appWidgets app) 4 "threshold" "0.5"
            snapshotStillCurrent app afterBridge >>= (`shouldSatisfy` isLeft)

            afterWidget <- requireSnapshot app
            _ <- EventBus.bumpGeneration (appEvents app)
            snapshotStillCurrent app afterWidget >>= (`shouldSatisfy` isLeft)

    it
        "replays compiled and interpreted context in a fresh process without touching live state"
        $ withSystemTempDirectory "sabela-materialize-spec"
        $ \workDir -> do
            requireLiveIntegration
            TIO.writeFile (workDir </> "input.txt") "x"
            app <- newApp workDir Set.empty Nothing Nothing [buildTimeSupportDir]
            let notebook =
                    Notebook
                        "materialize"
                        [ mkCell 1 "-- compile: Materialized.Seed\ninc x = x + 1"
                        , mkCell
                            2
                            ( T.unlines
                                [ "putStrLn \"error: harmless replay output\""
                                , "contents <- readFile \"input.txt\""
                                , "seed = inc (length contents)"
                                , "exportBridge \"fromScratch\" (show seed)"
                                , "exportBridge _ _ = error \"shadowed until the next prelude\""
                                ]
                            )
                        , mkCell
                            3
                            ( T.unlines
                                [ "exportBridge \"fromNext\" _bridge_fromScratch"
                                , "bridgeSeed = seed + (read _bridge_fromScratch :: Int) - seed"
                                , "_sabelaEvalPure _ = pure \"shadowed by the last cell\""
                                ]
                            )
                        ]
                candidateSource =
                    T.unlines
                        [ "-- cabal: build-depends: containers"
                        , "import qualified Data.Map.Strict as M"
                        , "bridgeSeed + read _bridge_fromNext + M.size (M.fromList [(1 :: Int, ())]) + 37"
                        ]
                candidate =
                    CandidateSpec
                        { candidateMetadataSource = candidateSource
                        , candidateSetup = "import qualified Data.Map.Strict as M"
                        , candidateExpression =
                            Just
                                "bridgeSeed + read _bridge_fromNext + M.size (M.fromList [(1 :: Int, ())]) + 37"
                        , candidateReplacesCellId = Nothing
                        , candidateDeliberate = False
                        , candidateReplay = ReplayExecuting
                        }
            modifyNotebook (appNotebook app) (const notebook)
            notebookBefore <- readNotebook (appNotebook app)
            depsBefore <- liveDeps app
            liveBefore <- getHaskellSession (appSessions app)
            scratchDirsBefore <- scratchDirectories (envTmpDir (appEnv app))

            completed <- timeout (180 * 1000000) (runDisposableTry app candidate)
            result <-
                maybe
                    (expectationFailure "disposable materialization timed out" >> fail "unreachable")
                    pure
                    completed

            disposableRoute result `shouldBe` "disposable_scratch"
            result `shouldSatisfy` ((== DisposableOk) . disposableVerdict)
            disposableType result `shouldSatisfy` maybe False (T.isInfixOf "Int")
            T.strip (disposableStdout result) `shouldBe` "42"
            disposableFailure result `shouldBe` Nothing
            disposableReplayedCells result `shouldBe` [1, 2, 3]
            disposableDependencies result `shouldSatisfy` ("containers" `elem`)

            readNotebook (appNotebook app) `shouldReturn` notebookBefore
            liveDeps app `shouldReturn` depsBefore
            isNothing <$> getHaskellSession (appSessions app) `shouldReturn` True
            isNothing liveBefore `shouldBe` True
            scratchDirectories (envTmpDir (appEnv app)) `shouldReturn` scratchDirsBefore

    it
        "compiles a gate candidate against the cells above without running them"
        $ withSystemTempDirectory "sabela-gate-compile-only"
        $ \workDir -> do
            requireLiveIntegration
            app <- newApp workDir Set.empty Nothing Nothing [buildTimeSupportDir]
            let marker = workDir </> "upstream-ran.txt"
                notebook =
                    Notebook
                        "gate-compile-only"
                        [ mkCell 1 (T.unlines ["writeFile " <> T.pack (show marker) <> " \"ran\"", "base = 41 :: Int"])
                        , mkCell 2 "boom <- (error \"upstream was run\" :: IO Int)"
                        ]
                candidate = compileGateSpec Nothing "answer = base + boom"
            modifyNotebook (appNotebook app) (const notebook)

            result <- requireCompleted (runDisposableTry app candidate)
            disposableFailure result `shouldBe` Nothing
            disposableVerdict result `shouldBe` DisposableOk
            disposableReplayedCells result `shouldBe` [1, 2]
            doesFileExist marker `shouldReturn` False

            -- The same candidate against the same notebook is answered from the memo.
            againStart <- getMonotonicTimeNSec
            again <- requireCompleted (runDisposableTry app candidate)
            againEnd <- getMonotonicTimeNSec
            again `shouldBe` result
            nsToSeconds (againEnd - againStart) `shouldSatisfy` (< 1)

            -- A type error in the candidate is still a type error.
            wrong <- requireCompleted (runDisposableTry app (compileGateSpec Nothing "answer = base + True"))
            disposableVerdict wrong `shouldBe` DisposableCompileError

    it
        "falls back to running the cells above when one cannot be replayed compile-only"
        $ withSystemTempDirectory "sabela-gate-fallback"
        $ \workDir -> do
            requireLiveIntegration
            app <- newApp workDir Set.empty Nothing Nothing [buildTimeSupportDir]
            let marker = workDir </> "upstream-ran.txt"
                notebook =
                    Notebook
                        "gate-fallback"
                        [ mkCell 1 (T.unlines ["writeFile " <> T.pack (show marker) <> " \"ran\"", "base = 41 :: Int"])
                        , -- A splice that reads a bound value needs that value at compile time.
                          mkCell
                            2
                            ( T.unlines
                                [ "-- cabal: build-depends: template-haskell"
                                , ":set -XTemplateHaskell"
                                , "import Language.Haskell.TH (Exp (..), Lit (..))"
                                , "n <- pure (1 :: Integer)"
                                , "mixed = base + $(pure (LitE (IntegerL n)))"
                                ]
                            )
                        ]
                candidate = compileGateSpec Nothing "answer = mixed + 1"
            modifyNotebook (appNotebook app) (const notebook)

            result <- requireCompleted (runDisposableTry app candidate)
            disposableFailure result `shouldBe` Nothing
            disposableVerdict result `shouldBe` DisposableOk
            doesFileExist marker `shouldReturn` True

    it
        "reuses a cached package environment: an identical retry is a bucket hit"
        $ withSystemTempDirectory "sabela-materialize-cache-hit"
        $ \workDir -> do
            requireLiveIntegration
            app <- newApp workDir Set.empty Nothing Nothing [buildTimeSupportDir]
            let candidate = newPackageCandidate "split"

            first <- requireCompleted (runDisposableTry app candidate)
            disposableFailure first `shouldBe` Nothing
            first `shouldSatisfy` ((== DisposableOk) . disposableVerdict)

            let cacheRootBefore = tryCacheRoot (envTmpDir (appEnv app))
            bucketsBefore <- listCacheBuckets cacheRootBefore
            witnesses <- mapM (plantWitness cacheRootBefore) bucketsBefore

            secondStart <- getMonotonicTimeNSec
            second <- requireCompleted (runDisposableTry app candidate)
            secondEnd <- getMonotonicTimeNSec
            disposableFailure second `shouldBe` Nothing
            second `shouldSatisfy` ((== DisposableOk) . disposableVerdict)

            let cacheRoot = tryCacheRoot (envTmpDir (appEnv app))
            buckets <- listCacheBuckets cacheRoot
            length buckets `shouldBe` 1
            mapM_
                (\b -> hasCompleteMarker cacheRoot b `shouldReturn` True)
                buckets
            mapM_ (\w -> doesFileExist w `shouldReturn` True) witnesses
            nsToSeconds (secondEnd - secondStart) `shouldSatisfy` (< 30)

    it
        "breaches its build budget with actionable guidance, SHELVING the cache"
        $ withSystemTempDirectory "sabela-materialize-build-budget"
        $ \workDir ->
            bracket_
                (setEnv "SABELA_TRY_BUILD_TIMEOUT_SECONDS" "1")
                (unsetEnv "SABELA_TRY_BUILD_TIMEOUT_SECONDS")
                $ do
                    requireLiveIntegration
                    app <- newApp workDir Set.empty Nothing Nothing [buildTimeSupportDir]
                    liveBefore <- getHaskellSession (appSessions app)
                    let candidate = newPackageCandidate "split"

                    result <- requireCompleted (runDisposableTry app candidate)
                    disposableVerdict result `shouldBe` DisposableTimedOut
                    let message = maybe "" failureMessage (disposableFailure result)
                    message `shouldSatisfy` T.isInfixOf "heavy dependency"
                    message `shouldSatisfy` T.isInfixOf "-- cabal:"
                    maybe StagePlan failureStage (disposableFailure result)
                        `shouldBe` StageSession

                    isNothing <$> getHaskellSession (appSessions app) `shouldReturn` True
                    isNothing liveBefore `shouldBe` True

                    let cacheRoot = tryCacheRoot (envTmpDir (appEnv app))
                    buckets <- listCacheBuckets cacheRoot
                    buckets `shouldNotBe` []
                    completeMarkers <- mapM (hasCompleteMarker cacheRoot) buckets
                    or completeMarkers `shouldBe` False
