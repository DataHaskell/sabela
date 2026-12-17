{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

{- | Column classification and affinity rules for the Visualize domain.
Infers each column's semantic role from its Haskell type and sample profile,
so both the Design panel and @siza@ propose identical axes and joins.
-}
module Sabela.Api.Viz.Role (
    ColumnProfile (..),
    ColumnKind (..),
    ColumnRole (..),
    profilesFromVizColumns,
    baseType,
    columnKind,
    isNumericColumn,
    looksLikeYears,
    columnRole,
    repeats,
    bestLabel,
    groupsUpTo,
    headlineFirst,
    aggregatesFor,
    pickLike,
) where

import Control.Applicative ((<|>))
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
import Data.Char (isAlphaNum)
import Data.Foldable (asum)
import Data.List (find, sortOn, zip5)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Sabela.Api.Viz.Columns (VizColumns (..))
import Text.Read (readMaybe)

data ColumnProfile = ColumnProfile
    { cpName :: !Text
    , cpRaw :: !Text
    , cpType :: !(Maybe Text)
    , cpDistinct :: !(Maybe Int)
    , cpBlanks :: !Int
    , cpSampled :: !Int
    , cpRows :: !Int
    , cpSamples :: ![Text]
    }
    deriving (Eq, Generic, Show)

instance FromJSON ColumnProfile where
    parseJSON = withObject "ColumnProfile" $ \o ->
        ColumnProfile
            <$> o .: "name"
            <*> o .:? "raw" .!= ""
            <*> o .:? "type"
            <*> o .:? "distinct"
            <*> o .:? "blanks" .!= 0
            <*> o .:? "sampled" .!= 0
            <*> o .:? "rows" .!= 0
            <*> o .:? "samples" .!= []

instance ToJSON ColumnProfile where
    toJSON c =
        object
            [ "name" .= cpName c
            , "raw" .= cpRaw c
            , "type" .= cpType c
            , "distinct" .= cpDistinct c
            , "blanks" .= cpBlanks c
            , "sampled" .= cpSampled c
            , "rows" .= cpRows c
            , "samples" .= cpSamples c
            ]

data ColumnKind = KindNumber | KindTime | KindText
    deriving (Eq, Ord, Show)

data ColumnRole
    = RoleConstant
    | RoleTime
    | RoleCategory
    | RoleLabel
    | RoleIdentifier
    | RoleMeasure
    deriving (Eq, Ord, Show)

profilesFromVizColumns :: VizColumns -> [ColumnProfile]
profilesFromVizColumns vc =
    [ ColumnProfile
        { cpName = n
        , cpRaw = raw
        , cpType = Just (if raw == "Text" then "nominal" else "quantitative")
        , cpDistinct = d
        , cpBlanks = b
        , cpSampled = vcSampled vc
        , cpRows = vcRows vc
        , cpSamples = s
        }
    | (n, raw, d, b, s) <-
        zip5
            (vcCols vc)
            (vcTypes vc ++ repeat "")
            (map Just (vcDistinct vc) ++ repeat Nothing)
            (vcBlanks vc ++ repeat 0)
            (vcSamples vc ++ repeat [])
    ]

baseType :: ColumnProfile -> Text
baseType c = stripParens (stripMaybe (T.strip (cpRaw c)))
  where
    stripMaybe t = fromMaybe t (T.stripPrefix "Maybe " t)
    stripParens t = fromMaybe t (T.stripPrefix "(" t >>= T.stripSuffix ")")

integerTypes :: Set Text
integerTypes =
    S.fromList
        [ "Int"
        , "Integer"
        , "Word"
        , "Int8"
        , "Int16"
        , "Int32"
        , "Int64"
        , "Word8"
        , "Word16"
        , "Word32"
        , "Word64"
        , "Natural"
        ]

numberTypes :: Set Text
numberTypes =
    S.union integerTypes (S.fromList ["Double", "Float", "Scientific"])

columnKind :: ColumnProfile -> ColumnKind
columnKind c
    | S.member t numberTypes = KindNumber
    | any (`T.isInfixOf` t) ["Day", "UTCTime", "LocalTime", "ZonedTime"] = KindTime
    | T.null t = case cpType c of
        Just "quantitative" -> KindNumber
        Just "temporal" -> KindTime
        _ -> KindText
    | otherwise = KindText
  where
    t = baseType c

isNumericColumn :: ColumnProfile -> Bool
isNumericColumn c = columnKind c == KindNumber

nameTokens :: Text -> [Text]
nameTokens = filter (not . T.null) . T.split (not . isAlphaNum) . T.toLower

hasWord :: [Text] -> Text -> Bool
hasWord ws t = any (`elem` ws) (nameTokens t)

looksLikeYears :: ColumnProfile -> Bool
looksLikeYears c
    | not (S.member (baseType c) integerTypes) = False
    | hasWord ["year", "yr"] (cpName c) = null nums || allInRange
    | otherwise = allInRange && fromMaybe 0 (cpDistinct c) <= 300
  where
    nums = mapMaybe (readMaybe . T.unpack :: Text -> Maybe Double) (cpSamples c)
    isYear v = fromIntegral (round v :: Integer) == v && v >= 1500 && v <= 2200
    allInRange = not (null nums) && all isYear nums

columnRole :: ColumnProfile -> ColumnRole
columnRole c
    | known && n > 1 && d <= 1 = RoleConstant
    | otherwise = case columnKind c of
        KindTime -> RoleTime
        KindNumber
            | looksLikeYears c -> RoleTime
            | whole && known && d == n && n > 10 && hasWord idWords (cpName c) ->
                RoleIdentifier
            | whole && known && d <= 10 && n >= 5 * d -> RoleCategory
            | otherwise -> RoleMeasure
        KindText
            | known && n > 1 && d == n -> RoleLabel
            | otherwise -> RoleCategory
  where
    n = cpSampled c
    d = fromMaybe 0 (cpDistinct c)
    known = isJust (cpDistinct c) && n > 0
    whole = S.member (baseType c) integerTypes
    idWords = ["id", "key", "code", "index", "rank", "no", "num", "number", "zip", "fips"]

repeats :: ColumnProfile -> Bool
repeats c = case cpDistinct c of
    Just d | cpSampled c > 0 && d >= cpSampled c -> False
    _ -> True

bestLabel :: [ColumnProfile] -> Maybe ColumnProfile
bestLabel = listToMaybe . sortOn (Down . avgLen)
  where
    avgLen c = case cpSamples c of
        [] -> 0 :: Double
        ss -> fromIntegral (sum (map T.length ss)) / fromIntegral (length ss)

groupsUpTo :: Int -> [ColumnProfile] -> [ColumnProfile]
groupsUpTo cap =
    sortOn (fromMaybe 0 . cpDistinct)
        . filter (maybe True (\d -> d >= 2 && d <= cap) . cpDistinct)

headlineFirst :: [ColumnProfile] -> [ColumnProfile]
headlineFirst cols = headCols ++ restCols
  where
    isHead c = any (`T.isInfixOf` T.toLower (cpName c)) headlineWords
    headlineWords =
        [ "total"
        , "amount"
        , "value"
        , "sales"
        , "revenue"
        , "population"
        , "income"
        , "price"
        , "count"
        , "gdp"
        ]
    headCols = filter isHead cols
    restCols = filter (not . isHead) cols

aggregatesFor :: Maybe ColumnProfile -> [Text]
aggregatesFor mCol
    | maybe True isNumericColumn mCol =
        ["", "sum", "mean", "median", "min", "max", "count"]
    | otherwise = ["", "count"]

roleAffinity :: ColumnRole -> [ColumnRole]
roleAffinity r = case r of
    RoleTime -> [RoleTime, RoleCategory, RoleLabel]
    RoleCategory -> [RoleCategory, RoleLabel, RoleTime]
    RoleLabel -> [RoleLabel, RoleCategory, RoleIdentifier]
    RoleMeasure -> [RoleMeasure]
    RoleIdentifier -> [RoleIdentifier, RoleLabel, RoleCategory]
    RoleConstant -> [RoleCategory, RoleLabel]

bestOfRole :: ColumnRole -> [ColumnProfile] -> Maybe ColumnProfile
bestOfRole role cols = case role of
    RoleMeasure -> listToMaybe (headlineFirst matching)
    RoleLabel -> bestLabel matching
    RoleCategory -> listToMaybe (groupsUpTo 50 matching) <|> listToMaybe matching
    _ -> listToMaybe matching
  where
    matching = filter ((== role) . columnRole) cols

pickLike ::
    Maybe ColumnProfile ->
    [ColumnProfile] ->
    Set Text ->
    Maybe ColumnKind ->
    Maybe ColumnProfile
pickLike mWas cols used mNeed =
    sameName <|> byAffinity <|> fallback
  where
    ok = filter (\c -> maybe True (== columnKind c) mNeed) cols
    free = filter (\c -> not (S.member (cpName c) used)) ok
    sameName = mWas >>= \w -> find (\c -> cpName c == cpName w) free
    mRole = columnRole <$> mWas
    byAffinity = mRole >>= \r -> asum [bestOfRole ar free | ar <- roleAffinity r]
    fallback
        | mRole == Just RoleMeasure || mNeed == Just KindNumber =
            find (\c -> columnRole c `elem` [RoleMeasure, RoleTime]) free
        | otherwise =
            let mKind = columnKind <$> mWas
             in find (\c -> mKind == Just (columnKind c) && columnRole c /= RoleConstant) free
                    <|> find ((/= RoleConstant) . columnRole) free
                    <|> listToMaybe free
