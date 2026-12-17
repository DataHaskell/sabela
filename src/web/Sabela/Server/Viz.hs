{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | @POST /api/viz/source@: the canonical Haskell for a chart spec, and
whether the cell it is meant for is the builder's to rewrite. One
implementation serves the Design panel and the model's chart tool.
-}
module Sabela.Server.Viz (
    vizSourceH,
    vizSourceFor,
    vizJoinH,
    vizColumnsH,
    vizValuesH,
) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (catMaybes, fromMaybe, maybeToList)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Servant (Handler)

import Data.Aeson (FromJSON (..), decodeStrict')
import Data.Char (isAlphaNum, isLower)
import qualified Data.Text.Encoding as TE
import Sabela.AI.Doc (cellHash)
import Sabela.Api.Viz
import Sabela.Api.Viz.Advice (ChartAdvice, chartAdviceFor, typeChangeAdvice)
import Sabela.Api.Viz.Columns (VizColumns (..), VizValues (..), noColumns)
import Sabela.Api.Viz.Default (
    defaultSpecFor,
    fitPieShelves,
    fitScatterAxes,
    refitForMark,
    shelfKeys,
 )
import Sabela.Api.Viz.Filter (
    ChartDataExpr (..),
    isBindingName,
    parseChartData,
    renderChartData,
 )
import Sabela.Api.Viz.Join (JoinPlanRequest, JoinPlanResult, planJoin)
import Sabela.Api.Viz.Source
import Sabela.Model (Cell (..), CellType (..), Notebook (..), OutputItem (..), lookupCell)
import Sabela.Output.Optional (OptionalDisplay (..), lazyVizProfileDisplays)
import qualified Sabela.SessionTypes as ST
import Sabela.State (App (..))
import Sabela.State.NotebookStore (readNotebook)
import Sabela.State.SessionManager (getHaskellSession)

vizSourceH :: App -> VizSourceRequest -> Handler VizSourceResult
vizSourceH app req = liftIO $ do
    nb <- readNotebook (appNotebook app)
    pure (vizSourceFor nb req)

vizJoinH :: JoinPlanRequest -> Handler JoinPlanResult
vizJoinH = pure . planJoin

-- | The pure decision, given the notebook as it stands.
vizSourceFor :: Notebook -> VizSourceRequest -> VizSourceResult
vizSourceFor nb req = case vsrCellId req >>= (`lookupCell` nb) of
    Nothing ->
        let d = resolveDataExpr req Nothing
         in VizSourceResult
                { vsSource = specToSourceWithImports neededImports d resolvedSpec
                , vsOwnership = OwnNew
                , vsMessage = "A new chart cell."
                , vsDataExpr = d
                , vsCellHash = Nothing
                , vsSpec = Just resolvedSpec
                , vsParsedData = Just (parseChartData d)
                , vsAdvice = advice
                }
    Just cell ->
        let d = resolveDataExpr req (dataExprOf (cellSource cell))
            carried = firstJust (map (specFromOutput . oiOutput) (cellOutputs cell))
            own = case carried of
                Just spec -> ownership spec (cellSource cell)
                Nothing
                    | T.null (T.strip (cellSource cell)) -> OwnCanonical
                    | otherwise -> OwnEdited
         in VizSourceResult
                { vsSource = specToSourceWithImports neededImports d resolvedSpec
                , vsOwnership = own
                , vsMessage = message own
                , vsDataExpr = d
                , vsCellHash = Just (cellHash cell)
                , vsSpec = Just resolvedSpec
                , vsParsedData = Just (parseChartData d)
                , vsAdvice = advice
                }
  where
    (resolvedSpec, advice) = resolveSpecAndAdvice req
    otherSources =
        [ cellSource c
        | c <- nbCells nb
        , cellType c == CodeCell
        , Just (cellId c) /= vsrCellId req
        ]
    neededImports = missingVizImports otherSources
    firstJust xs = case catMaybes xs of
        (x : _) -> Just x
        [] -> Nothing

resolveDataExpr :: VizSourceRequest -> Maybe Text -> Text
resolveDataExpr req cellExpr =
    let base = maybe "_data" T.strip (vsrData req <|> cellExpr)
     in case vsrFilters req of
            Just fs | isBindingName base -> renderChartData (FilteredBinding base fs)
            _ -> base

resolveSpecAndAdvice :: VizSourceRequest -> (VizSpec, [ChartAdvice])
resolveSpecAndAdvice req = case (vsrSpec req, vsrColumns req, vsrTargetMark req) of
    (Nothing, Just cols, mMark) ->
        let s = defaultSpecFor cols mMark (fromMaybe [] (vsrPair req))
         in (s, chartAdviceFor cols s)
    (Just before, Just cols, Just targetMark) ->
        let auto = S.fromList (fromMaybe shelfKeys (vsrAutoKeys req))
            after = refitForMark before targetMark cols auto
            note = maybeToList (typeChangeAdvice before after)
         in (after, note ++ chartAdviceFor cols after)
    (Just s, Just cols, Nothing) ->
        let fitted = fitScatterAxes cols (fitPieShelves s)
         in (fitted, chartAdviceFor cols fitted)
    (Just s, Nothing, _) -> (s, [])
    (Nothing, Nothing, mMark) ->
        (VizSpec (VizLayer mMark []) [] Nothing Nothing Nothing Nothing, [])

message :: VizOwnership -> Text
message o = case o of
    OwnCanonical -> "This chart cell is managed by the builder; it is rewritten in place."
    OwnEdited ->
        "This cell was edited by hand beyond what the builder writes, so the builder "
            <> "puts a fresh chart after it and leaves this one untouched."
    OwnNew -> "A new chart cell."

{- | @GET /api/viz/columns?binding=df&key=a&key=b@: the columns of a frame
the kernel holds, typed or not, with what each holds, so a builder can choose
among them before any chart or table has shown them. The keys, when given,
are counted as a combination.
-}
vizColumnsH :: App -> Maybe Text -> [Text] -> Handler VizColumns
vizColumnsH app mBinding keys = liftIO $ case mBinding of
    Just b | validBinding b -> do
        mSess <- getHaskellSession (appSessions app)
        case mSess of
            Nothing -> pure (noColumns b "no kernel is running")
            Just backend -> do
                (out, err) <- runWithProfileDefs backend (profileCall b keys)
                pure $ case decodeStrict' (TE.encodeUtf8 (T.strip out)) of
                    Just p -> fromProfile b p
                    Nothing -> noColumns b (firstLine (if T.null err then out else err))
    Just b -> pure (noColumns b "not a binding name")
    Nothing -> pure (noColumns "" "binding is required")
  where
    firstLine t = case T.lines (T.strip t) of
        (l : _) -> l
        [] -> "the kernel said nothing"
    validBinding b = case T.uncons b of
        Just (c, rest) ->
            (isLower c || c == '_')
                && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest
        Nothing -> False

-- | The kernel call that profiles a binding; key names go in as string literals.
profileCall :: Text -> [Text] -> Text
profileCall b keys =
    "SabelaBase.putStrLn (_sabelaProfileJson "
        <> T.pack (show (map T.unpack keys))
        <> " "
        <> b
        <> ")"

-- | The kernel's profile of a frame, as it prints it.
data Profile = Profile
    { pfRows :: Int
    , pfSampled :: Int
    , pfNames :: [Text]
    , pfTypes :: [Text]
    , pfDistinct :: [Int]
    , pfBlanks :: [Int]
    , pfSamples :: [[Text]]
    , pfKeyDistinct :: Maybe Int
    }

-- | The kernel prints the profile as one array, in this order.
instance FromJSON Profile where
    parseJSON v = do
        (rows, sampled, names, types, distinct, blanks, samples, keyDistinct) <-
            parseJSON v
        pure (Profile rows sampled names types distinct blanks samples keyDistinct)

fromProfile :: Text -> Profile -> VizColumns
fromProfile b p =
    VizColumns
        { vcBinding = b
        , vcCols = pfNames p
        , vcTypes = pfTypes p
        , vcError = Nothing
        , vcRows = pfRows p
        , vcSampled = pfSampled p
        , vcDistinct = pfDistinct p
        , vcBlanks = pfBlanks p
        , vcSamples = pfSamples p
        , vcKeyDistinct = pfKeyDistinct p
        }

{- | @GET /api/viz/values?binding=df&column=c&by=m@: the values a column
holds, for a filter to choose among, ranked by their total of the measure.
-}
vizValuesH :: App -> Maybe Text -> Maybe Text -> Maybe Text -> Handler VizValues
vizValuesH app mBinding mColumn mBy = liftIO $ case (mBinding, mColumn) of
    (Just b, Just col) | validBindingName b -> do
        mSess <- getHaskellSession (appSessions app)
        case mSess of
            Nothing -> pure (VizValues col 0 [] (Just "no kernel is running"))
            Just backend -> do
                let call =
                        "SabelaBase.putStrLn (_sabelaValuesJson "
                            <> T.pack (show (T.unpack col))
                            <> " "
                            <> T.pack (show (maybe "" T.unpack mBy))
                            <> " "
                            <> b
                            <> ")"
                (out, err) <- runWithProfileDefs backend call
                pure $ case decodeStrict' (TE.encodeUtf8 (T.strip out)) of
                    Just (n, vs) -> VizValues col n vs Nothing
                    Nothing -> VizValues col 0 [] (Just (T.take 300 (if T.null err then out else err)))
    _ -> pure (VizValues "" 0 [] (Just "binding and column are required"))

validBindingName :: Text -> Bool
validBindingName b = case T.uncons b of
    Just (c, rest) ->
        (isLower c || c == '_')
            && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest
    Nothing -> False

runWithProfileDefs :: ST.SessionBackend -> Text -> IO (Text, Text)
runWithProfileDefs backend call = do
    (out, err) <- ST.sbRunBlock backend call
    if "not in scope" `T.isInfixOf` T.toLower err
        then do
            forM_ lazyVizProfileDisplays $ \od ->
                void
                    ( try (ST.sbRunBlock backend (odDefs od)) ::
                        IO (Either SomeException (Text, Text))
                    )
            ST.sbRunBlock backend call
        else pure (out, err)
