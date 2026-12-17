{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

{- | Typed row-filter algebra and total Haskell expression printer/parser.
Replaces the JavaScript regular expressions in @26p-chart-filter.js@ so
filtered table expressions round-trip cleanly without brittle regex matching.
-}
module Sabela.Api.Viz.Filter (
    RowFilter (..),
    ChartDataExpr (..),
    filterIsActive,
    isBindingName,
    renderFilter,
    renderChartData,
    parseChartData,
    hsStringLit,
) where

import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import Data.Char (isAlphaNum, isLower)
import Data.Either (lefts, rights)
import Data.Maybe (catMaybes, isJust)
import Data.Monoid (Last (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Text.Read (readMaybe)

data RowFilter
    = FilterIn !Text ![Text]
    | FilterNotIn !Text ![Text]
    | FilterRange !Text !(Maybe Double) !(Maybe Double)
    deriving (Eq, Generic, Show)

instance ToJSON RowFilter where
    toJSON (FilterIn col vs) =
        object ["column" .= col, "mode" .= ("in" :: Text), "values" .= vs]
    toJSON (FilterNotIn col vs) =
        object ["column" .= col, "mode" .= ("notIn" :: Text), "values" .= vs]
    toJSON (FilterRange col lo hi) =
        object
            [ "column" .= col
            , "mode" .= ("range" :: Text)
            , "min" .= maybe "" formatBound lo
            , "max" .= maybe "" formatBound hi
            ]

instance FromJSON RowFilter where
    parseJSON = withObject "RowFilter" $ \o -> do
        col <- o .: "column"
        mode <- o .: "mode"
        case (mode :: Text) of
            "in" -> FilterIn col <$> o .:? "values" .!= []
            "notIn" -> FilterNotIn col <$> o .:? "values" .!= []
            "range" -> do
                loTxt <- o .:? "min" .!= ("" :: Text)
                hiTxt <- o .:? "max" .!= ("" :: Text)
                pure (FilterRange col (parseBound loTxt) (parseBound hiTxt))
            other -> fail ("unknown filter mode: " <> T.unpack other)

data ChartDataExpr
    = FilteredBinding !Text ![RowFilter]
    | RawExpr !Text
    deriving (Eq, Generic, Show)

instance ToJSON ChartDataExpr where
    toJSON (FilteredBinding base fs) =
        object ["kind" .= ("filtered" :: Text), "base" .= base, "filters" .= fs]
    toJSON (RawExpr raw) =
        object ["kind" .= ("raw" :: Text), "expr" .= raw]

instance FromJSON ChartDataExpr where
    parseJSON = withObject "ChartDataExpr" $ \o -> do
        kind <- o .: "kind"
        case (kind :: Text) of
            "filtered" -> FilteredBinding <$> o .: "base" <*> o .:? "filters" .!= []
            "raw" -> RawExpr <$> o .: "expr"
            other -> fail ("unknown chart data kind: " <> T.unpack other)

filterIsActive :: RowFilter -> Bool
filterIsActive (FilterIn _ vs) = not (null vs)
filterIsActive (FilterNotIn _ vs) = not (null vs)
filterIsActive (FilterRange _ lo hi) = isJust lo || isJust hi

hsStringLit :: Text -> Text
hsStringLit t = "\"" <> T.concatMap escape t <> "\""
  where
    escape '\\' = "\\\\"
    escape '"' = "\\\""
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c = T.singleton c

formatBound :: Double -> Text
formatBound d
    | fromIntegral i == d && abs d < 1e15 = T.pack (show i)
    | otherwise = T.pack (show d)
  where
    i = round d :: Integer

parseBound :: Text -> Maybe Double
parseBound t
    | T.null (T.strip t) = Nothing
    | otherwise = readMaybe (T.unpack (T.strip t))

renderFilter :: RowFilter -> Text
renderFilter (FilterIn col vs) =
    "DT.filterBy (`elem` ["
        <> T.intercalate ", " (map hsStringLit vs)
        <> "]) (DT.col @"
        <> hsStringLit col
        <> ")"
renderFilter (FilterNotIn col vs) =
    "DT.filterBy (`notElem` ["
        <> T.intercalate ", " (map hsStringLit vs)
        <> "]) (DT.col @"
        <> hsStringLit col
        <> ")"
renderFilter (FilterRange col lo hi) =
    "DT.filterBy (\\v -> "
        <> T.intercalate " && " conds
        <> ") (DT.col @"
        <> hsStringLit col
        <> ")"
  where
    conds =
        catMaybes
            [ (\v -> "v >= " <> formatBound v) <$> lo
            , (\v -> "v <= " <> formatBound v) <$> hi
            ]

renderChartData :: ChartDataExpr -> Text
renderChartData (RawExpr raw) = T.strip raw
renderChartData (FilteredBinding base fs) =
    case filter filterIsActive fs of
        [] -> base
        active ->
            "(" <> T.intercalate " |> " (base : map renderFilter active) <> ")"

isBindingName :: Text -> Bool
isBindingName t = case T.uncons t of
    Just (c, rest) ->
        (isLower c || c == '_')
            && T.all (\x -> isAlphaNum x || x == '_' || x == '\'') rest
    Nothing -> False

parseChartData :: Text -> ChartDataExpr
parseChartData raw =
    let t = T.strip raw
     in if isBindingName t
            then FilteredBinding t []
            else case parsePipeline t of
                Just (base, fs) -> FilteredBinding base fs
                Nothing -> RawExpr t

parsePipeline :: Text -> Maybe (Text, [RowFilter])
parsePipeline t = do
    inner <- T.stripPrefix "(" t >>= T.stripSuffix ")"
    case splitOutsideStrings " |> " inner of
        (base : rest) | isBindingName (T.strip base) && not (null rest) -> do
            fs <- mapM (parseFilterStep . T.strip) rest
            pure (T.strip base, fs)
        _ -> Nothing

parseFilterStep :: Text -> Maybe RowFilter
parseFilterStep step = do
    afterHead <- T.stripPrefix "DT.filterBy (" step
    (predPart, colPart) <- case splitOutsideStrings ") (DT.col @" afterHead of
        [p, c] -> Just (p, c)
        _ -> Nothing
    colLit <- T.stripSuffix ")" colPart
    col <- readHaskellString colLit
    parsePredicate col (T.strip predPart)

parsePredicate :: Text -> Text -> Maybe RowFilter
parsePredicate col p
    | Just rest <- T.stripPrefix "`elem` " p = FilterIn col <$> parseStringList rest
    | Just rest <- T.stripPrefix "`notElem` " p =
        FilterNotIn col <$> parseStringList rest
    | Just body <- T.stripPrefix "\\v -> " p = parseRangeConds col body
    | otherwise = Nothing

parseRangeConds :: Text -> Text -> Maybe RowFilter
parseRangeConds col body = do
    bounds <- mapM (parseOne . T.strip) (T.splitOn " && " body)
    let lo = lastJust (lefts bounds)
        hi = lastJust (rights bounds)
    if isJust lo || isJust hi then Just (FilterRange col lo hi) else Nothing
  where
    parseOne c
        | Just rhs <- T.stripPrefix "v >= " c = Left <$> parseBound rhs
        | Just rhs <- T.stripPrefix "v <= " c = Right <$> parseBound rhs
        | otherwise = Nothing
    lastJust = getLast . foldMap (Last . Just)

parseStringList :: Text -> Maybe [Text]
parseStringList t = do
    inner <- T.stripPrefix "[" (T.strip t) >>= T.stripSuffix "]"
    if T.null (T.strip inner)
        then Just []
        else mapM (readHaskellString . T.strip) (splitOutsideStrings "," inner)

readHaskellString :: Text -> Maybe Text
readHaskellString t = do
    inner <- T.stripPrefix "\"" t >>= T.stripSuffix "\""
    go (T.unpack inner) []
  where
    go [] acc = Just (T.pack (reverse acc))
    go ('\\' : '"' : cs) acc = go cs ('"' : acc)
    go ('\\' : '\\' : cs) acc = go cs ('\\' : acc)
    go ('\\' : 'n' : cs) acc = go cs ('\n' : acc)
    go ('\\' : 'r' : cs) acc = go cs ('\r' : acc)
    go ('\\' : 't' : cs) acc = go cs ('\t' : acc)
    go ('\\' : c : cs) acc = go cs (c : acc)
    go ('"' : _) _ = Nothing
    go (c : cs) acc = go cs (c : acc)

splitOutsideStrings :: Text -> Text -> [Text]
splitOutsideStrings sep = go False ""
  where
    sepLen = T.length sep
    go inStr acc rest
        | T.null rest = [acc]
        | not inStr && sep `T.isPrefixOf` rest =
            acc : go False "" (T.drop sepLen rest)
        | otherwise = case T.uncons rest of
            Nothing -> [acc]
            Just ('\\', r1) | inStr -> case T.uncons r1 of
                Just (c, r2) -> go True (acc <> "\\" <> T.singleton c) r2
                Nothing -> [acc <> "\\"]
            Just ('"', r1) -> go (not inStr) (acc <> "\"") r1
            Just (c, r1) -> go inStr (acc <> T.singleton c) r1
