{-# LANGUAGE OverloadedStrings #-}

{- | Putting the notebook back into a fresh session: writing out the compiled
modules, then re-running each replayable cell with the widget and bridge values
the snapshot captured.
-}
module Sabela.Session.Materialize.Replay (
    RenderContext (..),
    snapshotRenderContext,
    renderCell,
    executingBody,
    replayCells,
    offerDisplays,
    applyBridgeExports,
    loadCompiled,
) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, void)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

import Sabela.Bridge (bridgePreamble, widgetPreamble)
import Sabela.Compiled (CompilePlan (..), moduleFilePath)
import Sabela.Handlers.Shared (partitionExports)
import Sabela.Model (Cell (..))
import Sabela.Output (displayPrelude, parseMimeOutputs)
import Sabela.Output.Optional (OptionalDisplay (..))
import Sabela.Output.PreludeScope (disturbsPreludeScope)
import Sabela.Parse.QuasiSpan (withMaskedQuasiQuotes)
import Sabela.Session.Materialize.Run (
    runChecked,
    runLoadChecked,
 )
import Sabela.Session.MaterializeSnapshot (MaterializeSnapshot (..))
import Sabela.Session.MaterializeStage (MaterializeStage (..))
import qualified Sabela.SessionTypes as ST
import ScriptHs.Parser (ScriptFile (..), parseScriptNumbered)
import ScriptHs.Render (toGhciScript)

data RenderContext = RenderContext
    { rcBridgeValues :: M.Map Text Text
    , rcWidgetValues :: M.Map Int (M.Map Text Text)
    }

snapshotRenderContext :: MaterializeSnapshot -> RenderContext
snapshotRenderContext snapshot =
    RenderContext
        { rcBridgeValues = msBridgeValues snapshot
        , rcWidgetValues = msWidgetValues snapshot
        }

renderCell :: RenderContext -> M.Map Text Text -> Cell -> Text
renderCell = renderCellWith executingBody

-- | A cell's source as GHCi runs it.
executingBody :: Text -> Text
executingBody =
    withMaskedQuasiQuotes (toGhciScript . scriptLines . fst . parseScriptNumbered)

renderCellWith ::
    (Text -> Text) -> RenderContext -> M.Map Text Text -> Cell -> Text
renderCellWith body context bridge cell =
    widgetPreamble
        (cellId cell)
        (M.findWithDefault M.empty (cellId cell) (rcWidgetValues context))
        <> bridgePreamble bridge
        <> body (cellSource cell)

{- | Replay cells in order, each rendered by @body@ ('executingBody' to run
it, a compile-only render to leave its scope without running it). A cell in
@restorable@ is first run from its cache entry (the rewritten source and the
stdout it stored); if that restore fails the cell runs as written, so the
cache can only save time, never change the outcome.
-}
replayCells ::
    (Text -> Text) ->
    ST.SessionBackend ->
    [OptionalDisplay] ->
    RenderContext ->
    M.Map Int (Text, Text) ->
    [Cell] ->
    IO
        ( Either
            ([Int], Maybe Int, MaterializeStage, Text)
            ([Int], M.Map Text Text)
        )
replayCells body backend wanted context restorable = go True [] (rcBridgeValues context)
  where
    go _ done bridge [] = pure (Right (reverse done, bridge))
    go preludeReady done bridge (cell : rest) = do
        preludeResult <-
            if preludeReady
                then pure (Right ("", ""))
                else runChecked backend displayPrelude <* offerDisplays backend wanted
        case preludeResult of
            Left msg ->
                pure (Left (reverse done, Nothing, StagePrelude, msg))
            Right _ -> do
                result <- runCell bridge cell
                case result of
                    Left msg ->
                        pure
                            ( Left
                                (reverse done, Just (cellId cell), StageCellReplay, msg)
                            )
                    Right out ->
                        go
                            (not (disturbsPreludeScope (cellSource cell)))
                            (cellId cell : done)
                            (applyBridgeExports bridge out)
                            rest
    runCell bridge cell = case M.lookup (cellId cell) restorable of
        Just (hitSrc, storedOut) -> do
            restored <-
                runChecked
                    backend
                    (renderCellWith body context bridge cell{cellSource = hitSrc})
            case restored of
                Right (out, _) -> pure (Right (out <> "\n" <> storedOut))
                Left _ -> runAsWritten bridge cell
        Nothing -> runAsWritten bridge cell
    runAsWritten bridge cell =
        fmap fst <$> runChecked backend (renderCellWith body context bridge cell)

{- | The optional display blocks the live session has (a chart or picture
displays itself through them), offered to the trial session after each
prelude run; a block the environment cannot take fails quietly, as at startup.
-}
offerDisplays :: ST.SessionBackend -> [OptionalDisplay] -> IO ()
offerDisplays backend wanted =
    forM_ wanted $ \od -> do
        res <-
            try (ST.sbRunBlock backend (odDefs od)) ::
                IO (Either SomeException (Text, Text))
        case (res, odFallback od) of
            (Right (_, err), Just fb)
                | not (T.null (T.strip err)) ->
                    void (try (ST.sbRunBlock backend fb) :: IO (Either SomeException (Text, Text)))
            (Left _, Just fb) ->
                void (try (ST.sbRunBlock backend fb) :: IO (Either SomeException (Text, Text)))
            _ -> pure ()

applyBridgeExports :: M.Map Text Text -> Text -> M.Map Text Text
applyBridgeExports bridge rawOut =
    M.union
        (M.fromList [(name, T.strip value) | (name, value) <- exports])
        bridge
  where
    (exports, _) = partitionExports (parseMimeOutputs rawOut)

loadCompiled ::
    FilePath ->
    ST.SessionBackend ->
    CompilePlan ->
    IO (Either Text ())
loadCompiled projectDir backend cplan
    | M.null (cpModules cplan) = pure (Right ())
    | otherwise = do
        forM_ (M.toList (cpModules cplan)) $ \(name, source) -> do
            let path = projectDir </> moduleFilePath name
            createDirectoryIfMissing True (takeDirectory path)
            TIO.writeFile path source
        let moduleNames = M.keys (cpModules cplan)
            loadCommand =
                T.unwords
                    ( ":load"
                        : [T.pack (show (projectDir </> moduleFilePath name)) | name <- moduleNames]
                    )
        loaded <- runLoadChecked backend loadCommand
        case loaded of
            Left msg -> pure (Left msg)
            Right _ -> do
                imported <-
                    runChecked
                        backend
                        (T.unlines ["import " <> name | name <- moduleNames])
                pure (void imported)
