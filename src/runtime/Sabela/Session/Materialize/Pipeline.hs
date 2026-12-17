{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The ordered run inside a live disposable session: compiled modules, the
display prelude, the replayed cells, the safety prelude, and finally the
candidate itself. Each stage either yields to the next or ends the run.
-}
module Sabela.Session.Materialize.Pipeline (
    runMaterialized,
    runCandidate,
    evalCandidate,
) where

import Control.Exception (SomeException, displayException, try)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Text as T

import Data.Text (Text)
import Sabela.AI.Capabilities.Edit.CompileGate.Render (renderCompileOnly)
import Sabela.Bridge (bridgePreamble)
import Sabela.Diagnose.KnockOn (dropImportKnockOns)
import Sabela.Handlers.CellCache (cachedReplaySources)
import Sabela.Model (Cell (..))
import Sabela.Output (displayPrelude)
import Sabela.Output.Optional (optionalDisplays, wantedBy)
import Sabela.Reactivity (ExecutionPlan (..))
import Sabela.Session.Materialize.Candidate (
    CandidateSpec (..),
    ReplayMode (..),
    candidateSafetyPrelude,
    candidateTimeoutUs,
    partitionReplayCells,
    unrestrictedIOError,
 )
import Sabela.Session.Materialize.Replay (
    executingBody,
    loadCompiled,
    offerDisplays,
    replayCells,
    snapshotRenderContext,
 )
import Sabela.Session.Materialize.Result (failed, snapshotFailure)
import Sabela.Session.Materialize.Run (runChecked, runOptional)
import Sabela.Session.MaterializeSnapshot (
    MaterializeSnapshot,
    withCurrentSnapshot,
 )
import Sabela.Session.MaterializeStage (
    DisposableResult (..),
    DisposableVerdict (..),
    MaterializeStage (..),
    failureFor,
 )
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..))
import Sabela.State.NotebookStore (readNotebook)

runMaterialized ::
    App ->
    MaterializeSnapshot ->
    FilePath ->
    ExecutionPlan ->
    CandidateSpec ->
    DisposableResult ->
    IO () ->
    ST.SessionBackend ->
    IO DisposableResult
runMaterialized app snapshot projectDir plan spec base0 captureBaseline backend = do
    let context = snapshotRenderContext snapshot
        (skipped, toReplay) = partitionReplayCells (epCellsToRun plan)
        base = base0{disposableSkippedCells = skipped}
    compiled <- loadCompiled projectDir backend (epCompilePlan plan)
    nb <- readNotebook (appNotebook app)
    let wanted = filter (wantedBy nb) optionalDisplays
    case compiled of
        Left msg -> pure (failed base StageCompiled Nothing msg)
        Right () -> do
            preludeResult <-
                runChecked backend displayPrelude <* offerDisplays backend wanted
            case preludeResult of
                Left msg -> pure (failed base StagePrelude Nothing msg)
                Right _ -> do
                    captured <- try captureBaseline
                    case captured of
                        Left (e :: SomeException) ->
                            pure
                                ( failed
                                    base
                                    StagePrelude
                                    Nothing
                                    (T.pack (displayException e))
                                )
                        Right () -> do
                            replayed <- replayUpstream wanted context toReplay
                            case replayed of
                                Left (done, cid, stage, msg) ->
                                    pure
                                        (failed base stage cid msg)
                                            { disposableReplayedCells = compiledIds <> done
                                            }
                                Right (done, scratchBridge) ->
                                    afterReplay wanted base (compiledIds <> done) scratchBridge
  where
    compiledIds = map cellId (epCompileCells plan)

    -- A candidate that is only compiled needs the scope of the cells above,
    -- not their values: replay them compile-only, so a slow fit upstream never
    -- runs. A cell that cannot be compiled without running (a splice that
    -- reads a runtime value) sends the whole replay down the executing path,
    -- which re-declares every name, so the fallback can only cost time.
    replayUpstream wanted context toReplay
        | compileOnly = do
            quick <- replayCells renderCompileOnly backend wanted context M.empty toReplay
            case quick of
                Right ok -> pure (Right ok)
                Left _ -> executing
        | otherwise = executing
      where
        executing = do
            restorable <- cachedReplaySources app toReplay
            replayCells executingBody backend wanted context restorable toReplay

    compileOnly =
        candidateReplay spec == ReplayCompileOnly
            && isNothing (candidateExpression spec)

    -- Everything from the post-replay preludes to the candidate run. Split out
    -- so the replay staircase above stays readable.
    afterReplay wanted base replayedIds scratchBridge = do
        let carry result = result{disposableReplayedCells = replayedIds}
            stopAt stage msg = pure (carry (failed base stage Nothing msg))
        finalPrelude <-
            runChecked backend displayPrelude <* offerDisplays backend wanted
        case finalPrelude of
            Left msg -> stopAt StagePrelude msg
            Right _ -> do
                finalBridge <- runOptional backend (bridgePreamble scratchBridge)
                case finalBridge of
                    Left msg -> stopAt StageCellReplay msg
                    Right _ -> do
                        safety <-
                            runChecked backend (candidateSafetyPrelude spec)
                        case safety of
                            Left msg -> stopAt StageSafety msg
                            Right _ -> do
                                let candidateBase = carry base
                                candidate <-
                                    withCurrentSnapshot
                                        app
                                        snapshot
                                        (runCandidate backend spec candidateBase)
                                case candidate of
                                    Left message ->
                                        pure
                                            ( snapshotFailure
                                                candidateBase
                                                replayedIds
                                                message
                                            )
                                    Right result -> pure result

runCandidate ::
    ST.SessionBackend ->
    CandidateSpec ->
    DisposableResult ->
    IO DisposableResult
runCandidate backend spec base = do
    setupResult <-
        if T.null (T.strip (candidateSetup spec))
            then pure (Right ("", ""))
            else runChecked backend (candidateSetup spec)
    case setupResult of
        Left msg ->
            pure
                ( failed
                    base
                    StageCandidateSetup
                    Nothing
                    (dropImportKnockOns (candidateSetup spec) msg)
                )
        Right (setupOut, setupErr) -> case candidateExpression spec of
            Nothing ->
                pure
                    base
                        { disposableVerdict = DisposableOk
                        , disposableStdout = setupOut
                        , disposableStderr = setupErr
                        }
            Just expression -> evalCandidate backend expression base

{- | Evaluate the candidate with the pure evaluator, which admits a value only
after inferring a type that is not IO. One it declines as IO is reported with
that type and left unrun: a fresh project is not a sandbox.
-}
evalCandidate ::
    ST.SessionBackend -> Text -> DisposableResult -> IO DisposableResult
evalCandidate backend expression base = do
    generation <- ST.sbSessionGen backend
    result <-
        ST.sbEvalPureLive
            backend
            ST.PureEvalRequest
                { ST.pureEvalExpectedGeneration = generation
                , ST.pureEvalTimeoutUs = candidateTimeoutUs
                , ST.pureEvalExpression = expression
                }
    let out = ST.pureEvalOutput result
        err = ST.pureEvalError result
        inferredText = T.strip (ST.pureEvalInferredType result)
        inferred =
            if T.null inferredText
                then Nothing
                else Just inferredText
        finish verdict stage =
            base
                { disposableVerdict = verdict
                , disposableType = inferred
                , disposableStdout = out
                , disposableStderr = err
                , disposableFailure = failureFor verdict stage err
                }
    case ST.pureEvalVerdict result of
        ST.PureEvalSucceeded -> pure (finish DisposableOk StageCandidateRun)
        ST.PureEvalUnshowable -> pure (finish DisposableOk StageCandidateRun)
        ST.PureEvalRejected
            | unrestrictedIOError err -> pure (finish DisposableOk StageCandidateTypecheck)
            | otherwise -> pure (finish DisposableCompileError StageCandidateTypecheck)
        ST.PureEvalRuntimeError -> pure (finish DisposableRuntimeError StageCandidateRun)
        ST.PureEvalTimedOut -> pure (finish DisposableTimedOut StageCandidateRun)
        ST.PureEvalStale -> pure (finish DisposableUnavailable StageCandidateTypecheck)
        ST.PureEvalInvariantFailed -> pure (finish DisposableUnavailable StageCandidateRun)
        ST.PureEvalUnavailable -> pure (finish DisposableUnavailable StageCandidateRun)
