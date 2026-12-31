{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Sabela.Handlers.Exec (
    runAndBroadcast,
    execCell,
    execCellWith,
    isReplCrash,
    buildGhciScript,
    cellBody,
    storeBridgeExports,
    parseCellResult,
    classifyError,
    locateError,
) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, when)
import Data.IORef (readIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import GHC.Clock (getMonotonicTime)

import Sabela.AI.TypeOrigin (annotateExportedLines)
import Sabela.Api (RunResult (..))
import Sabela.Bridge (bridgePreamble, isTemplateHaskellOutput, widgetPreamble)
import Sabela.Deps (collectMetadata)
import Sabela.Errors (dropWarningBlocks, parseErrors, scrubHarnessFrames)
import Sabela.Errors.Json (annotateDefSites, parseJsonInteractive)
import Sabela.Handlers.CellCache (
    CacheMode (..),
    Runner (..),
    cacheModeFor,
    recordCell,
    restoreCell,
 )
import Sabela.Handlers.Lifecycle (handleKernelCrash, loadSabelaPrelude)
import Sabela.Handlers.Shared
import Sabela.Model (
    Cell (..),
    CellError (..),
    Notebook (..),
    NotebookEvent (..),
    OutputItem (..),
    textToMime,
 )
import Sabela.Output (parseMimeOutputs)
import Sabela.Output.Display (attributeInteractivePrint)
import Sabela.Output.PreludeScope (disturbsPreludeScope)
import Sabela.Parse (cellNames)
import Sabela.Parse.QuasiSpan (withMaskedQuasiQuotes)
import Sabela.Polyglot (foreignBindingsPreamble, isHostedPolyglot, lowerHostedCell)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..), forgetPrelude)
import Sabela.State.BridgeStore (getBridgeValues, setBridgeValue)
import Sabela.State.NotebookStore (readNotebook)
import Sabela.State.SessionManager (getHaskellSession)
import Sabela.State.WidgetStore (getWidgetValues)
import ScriptHs.Compiled (linePragmaTag)
import ScriptHs.Parser (CabalMeta (..), parseScriptNumbered)
import ScriptHs.Render (toGhciScriptTagged)

-- | Runs one cell and reports whether it succeeded, so a runner can suspend its consumers.
runAndBroadcast :: App -> Int -> Cell -> IO Bool
runAndBroadcast app gen cell = do
    broadcast app (EvCellUpdating (cellId cell))
    loadSabelaPrelude app
    (result, errs) <- execCellCached app gen cell
    when (disturbsPreludeScope (cellSource cell)) (forgetPrelude app)
    whenCurrentGen app gen $
        updateAndBroadcast
            app
            (\nb -> nb{nbCells = map (applyResult result) (nbCells nb)})
            ( EvCellResult
                (rrCellId result)
                (rrOutputs result)
                (rrError result)
                errs
                (rrWarnings result)
            )
    pure (isNothing (rrError result))

{- | Run a cell through the persistent cache: a @-- cache: persist@ cell with a
verified entry restores from it, and one without runs and is recorded. A
restore that does not go through falls back to running the cell.
-}
execCellCached :: App -> Int -> Cell -> IO (RunResult, [CellError])
execCellCached app gen cell = do
    mode <- cacheModeFor app gen cell
    mSess <- getHaskellSession (appSessions app)
    case (mode, mSess) of
        (Restore pc key dir m, Just backend) -> do
            restored <- restoreCell app (runner backend) pc key dir m cell
            maybe (runAndRecord pc key False backend) pure restored
        (Record pc key replace, Just backend) -> runAndRecord pc key replace backend
        _ -> execCell app cell
  where
    runner backend =
        Runner
            { runRaw = \c -> execCellRaw app c backend
            , replay = \cid rawOut ->
                storeAndParseCellResult app (ST.sbJsonDiagnostics backend) cid rawOut ""
            }
    runAndRecord pc key replace backend = do
        started <- getCurrentTime
        t0 <- getMonotonicTime
        (result, errs, rawOut) <- execCellRaw app cell backend
        t1 <- getMonotonicTime
        interrupted <- ST.sbRequestStale backend started
        when (isNothing (rrError result) && not interrupted) $
            recordCell app gen pc key replace cell rawOut (round ((t1 - t0) * 1000))
        pure (result, errs)

execCell :: App -> Cell -> IO (RunResult, [CellError])
execCell app cell = do
    mSess <- getHaskellSession (appSessions app)
    case mSess of
        Nothing -> pure (RunResult (cellId cell) [] (Just "No GHCi session") [], [])
        Just backend -> execCellWith app cell backend

execCellWith :: App -> Cell -> ST.SessionBackend -> IO (RunResult, [CellError])
execCellWith app cell backend = do
    (result, errs, _) <- execCellRaw app cell backend
    pure (result, errs)

-- | Run a cell and also hand back its raw stdout, which the cache stores.
execCellRaw ::
    App -> Cell -> ST.SessionBackend -> IO (RunResult, [CellError], Text)
execCellRaw app cell backend = do
    let jsonOn = ST.sbJsonDiagnostics backend
    ghci <- buildGhciScript app cell
    debugLog app $
        T.pack $
            "[handler] Cell " ++ show (cellId cell) ++ ":\n" ++ T.unpack ghci
    onLine <- mkStreamingCallback app (cellId cell)
    result <- try (ST.sbRunBlockStreaming backend ghci onLine)
    case result of
        Left (e :: SomeException) -> do
            handleKernelCrash app backend ("Kernel crashed: " <> T.pack (show e))
            pure
                ( RunResult
                    (cellId cell)
                    []
                    (Just ("Kernel crashed: " <> T.pack (show e)))
                    []
                , []
                , ""
                )
        Right (rawOut, rawErr) -> do
            parsed <- storeAndParseCellResult app jsonOn (cellId cell) rawOut rawErr
            (annotated, errs) <- annotateSuggestions app parsed
            when (isReplCrash rawErr) $
                handleKernelCrash app backend rawErr
            pure (annotated, errs, rawOut)

isReplCrash :: Text -> Bool
isReplCrash err = "repl failed" `T.isInfixOf` err

buildGhciScript :: App -> Cell -> IO Text
buildGhciScript app cell = do
    nb <- readNotebook (appNotebook app)
    cellWidgets <- getWidgetValues (appWidgets app) (cellId cell)
    bridgeVals <- getBridgeValues (appBridge app)
    let preamble =
            widgetPreamble (cellId cell) cellWidgets
                <> bridgePreamble bridgeVals
                <> foreignBindingsPreamble nb cell
        body
            | cellLang cell /= ST.Haskell && isHostedPolyglot nb =
                lowerHostedCell nb cell
            | otherwise = cellBody (cellId cell) (cellSource cell)
    pure (preamble <> body)

{- | The cell's own text as GHCi sees it, under this cell's LINE-pragma tag.
GHCi numbers @\<interactive\>@ across the whole session, so without the tag a
reported position is not a line of the cell — with it, a plain-text diagnostic
comes back as @sabela-cell-N:line:col@ whether or not JSON diagnostics are on.
-}
cellBody :: Int -> Text -> Text
cellBody cid =
    withMaskedQuasiQuotes $ \masked ->
        let (_, numbered) = parseScriptNumbered masked
         in toGhciScriptTagged (linePragmaTag cid) numbered

storeBridgeExports :: App -> Text -> IO ()
storeBridgeExports app rawOut = do
    let (exports, _) = partitionExports (parseMimeOutputs rawOut)
    forM_ exports $ \(name, val) ->
        setBridgeValue (appBridge app) name (T.strip val)

storeAndParseCellResult ::
    App -> Bool -> Int -> Text -> Text -> IO (RunResult, [CellError])
storeAndParseCellResult app jsonOn cid rawOut rawErr = do
    let (exports, normalItems) = partitionExports (parseMimeOutputs rawOut)
    forM_ exports $ \(name, val) ->
        setBridgeValue (appBridge app) name (T.strip val)
    parseCellItems jsonOn cid normalItems rawErr

parseCellResult :: Bool -> Int -> Text -> Text -> IO (RunResult, [CellError])
parseCellResult jsonOn cid rawOut rawErr =
    let (_, normalItems) = partitionExports (parseMimeOutputs rawOut)
     in parseCellItems jsonOn cid normalItems rawErr

parseCellItems ::
    Bool -> Int -> [(Text, Text)] -> Text -> IO (RunResult, [CellError])
parseCellItems jsonOn cid normalItems rawErr = do
    let outputs =
            [ OutputItem (textToMime m) b
            | (m, b) <- normalItems
            , not (T.null (T.strip b))
            ]
    pure $
        if jsonOn
            then
                let (errs, warns, residual) =
                        parseJsonInteractive (attributeInteractivePrint rawErr)
                    pseudoRaw = T.unlines (map (locateError cid) errs) <> residual
                 in (RunResult cid outputs (classifyError errs pseudoRaw) warns, errs)
            else
                let scrubbed = scrubHarnessFrames (attributeInteractivePrint rawErr)
                    errs = parseErrors scrubbed
                 in (RunResult cid outputs (classifyError errs scrubbed) [], errs)

annotateSuggestions ::
    App -> (RunResult, [CellError]) -> IO (RunResult, [CellError])
annotateSuggestions app res = do
    perhapsRes <- perhapsPass app res
    originsPass app perhapsRes

perhapsPass ::
    App -> (RunResult, [CellError]) -> IO (RunResult, [CellError])
perhapsPass app res@(rr, errs)
    | not (any (T.isInfixOf "Perhaps") (errorTexts res)) = pure res
    | otherwise = do
        resolve <- defSiteResolver app
        pure (mapErrorTexts (annotateDefSites resolve) (rr, errs))

{- | Verified façade facts on defined-in lines, on its own trigger: the
Perhaps guard above must not gate it (a type mismatch carries none).
-}
originsPass ::
    App -> (RunResult, [CellError]) -> IO (RunResult, [CellError])
originsPass app res
    | null (errorTexts res) = pure res
    | otherwise = do
        deps <- metaDeps . collectMetadata <$> readNotebook (appNotebook app)
        probe <- readIORef (appOriginsHook app)
        claims <- probe deps (T.unlines (errorTexts res))
        pure (mapErrorTexts (annotateExportedLines claims) res)

errorTexts :: (RunResult, [CellError]) -> [Text]
errorTexts (rr, errs) = maybe [] pure (rrError rr) ++ map ceMessage errs

mapErrorTexts ::
    (Text -> Text) -> (RunResult, [CellError]) -> (RunResult, [CellError])
mapErrorTexts ann (rr, errs) =
    ( rr{rrError = ann <$> rrError rr}
    , [e{ceMessage = ann (ceMessage e)} | e <- errs]
    )

defSiteResolver :: App -> IO (Text -> Maybe Int)
defSiteResolver app = do
    nb <- readNotebook (appNotebook app)
    let defMap =
            M.fromList
                [ (name, cellId c)
                | c <- nbCells nb
                , name <- S.toList (fst (cellNames (cellSource c)))
                ]
    pure (`M.lookup` defMap)

locateError :: Int -> CellError -> Text
locateError cid e = "cell " <> tShow cid <> linePart <> ": " <> ceMessage e
  where
    linePart = maybe "" (\l -> ", line " <> tShow l) (ceLine e)
    tShow = T.pack . show

classifyError :: [CellError] -> Text -> Maybe Text
classifyError errs rawErr
    | null errs && isTemplateHaskellOutput rawErr = Nothing
    | T.null cleaned = Nothing
    | otherwise = Just cleaned
  where
    cleaned =
        dropWarningBlocks
            . T.unlines
            . filter (not . isLinkerNoise)
            . T.lines
            $ rawErr
    isLinkerNoise l = "ld: warning:" `T.isPrefixOf` T.strip l
