{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The chart language and source-planning wire contract.
Re-exports 'VizSpec' types alongside folded request/result records for
@POST /api/viz/source@ so callers receive source, spec, filters, and advice in one call.
-}
module Sabela.Api.Viz (
    VizSpec (..),
    VizLayer (..),
    Enc (..),
    orderChannels,
    VizSourceRequest (..),
    mkVizSourceRequest,
    VizSourceResult (..),
    VizOwnership (..),
    channels,
    marks,
    aggregates,
    fieldTypes,
    scales,
    sorts,
    stacks,
    selections,
) where

import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Sabela.Api.Viz.Advice (ChartAdvice)
import Sabela.Api.Viz.Filter (ChartDataExpr, RowFilter)
import Sabela.Api.Viz.Role (ColumnProfile)
import Sabela.Api.Viz.Spec (Enc (..), VizLayer (..), VizSpec (..))
import Sabela.Api.Viz.Vocab

{- | Request to @POST /api/viz/source@.
Optionally carries column profiles, row filters, and mark-refit options so
default spec creation, filter rendering, and chart advice fold into one call.
-}
data VizSourceRequest = VizSourceRequest
    { vsrSpec :: Maybe VizSpec
    , vsrData :: Maybe Text
    , vsrCellId :: Maybe Int
    , vsrColumns :: Maybe [ColumnProfile]
    , vsrFilters :: Maybe [RowFilter]
    , vsrTargetMark :: Maybe Text
    , vsrAutoKeys :: Maybe [Text]
    , vsrPair :: Maybe [Text]
    }
    deriving (Eq, Show)

mkVizSourceRequest :: VizSpec -> Maybe Text -> Maybe Int -> VizSourceRequest
mkVizSourceRequest spec mData mCell =
    VizSourceRequest
        { vsrSpec = Just spec
        , vsrData = mData
        , vsrCellId = mCell
        , vsrColumns = Nothing
        , vsrFilters = Nothing
        , vsrTargetMark = Nothing
        , vsrAutoKeys = Nothing
        , vsrPair = Nothing
        }

instance FromJSON VizSourceRequest where
    parseJSON = withObject "VizSourceRequest" $ \o ->
        VizSourceRequest
            <$> o .:? "vsrSpec"
            <*> o .:? "vsrData"
            <*> o .:? "vsrCellId"
            <*> o .:? "vsrColumns"
            <*> o .:? "vsrFilters"
            <*> o .:? "vsrTargetMark"
            <*> o .:? "vsrAutoKeys"
            <*> o .:? "vsrPair"

instance ToJSON VizSourceRequest where
    toJSON r =
        object
            ( catMaybes
                [ ("vsrSpec" .=) <$> vsrSpec r
                , ("vsrData" .=) <$> vsrData r
                , ("vsrCellId" .=) <$> vsrCellId r
                , ("vsrColumns" .=) <$> vsrColumns r
                , ("vsrFilters" .=) <$> vsrFilters r
                , ("vsrTargetMark" .=) <$> vsrTargetMark r
                , ("vsrAutoKeys" .=) <$> vsrAutoKeys r
                , ("vsrPair" .=) <$> vsrPair r
                ]
            )

data VizOwnership = OwnCanonical | OwnEdited | OwnNew
    deriving (Eq, Show)

instance ToJSON VizOwnership where
    toJSON o = String $ case o of
        OwnCanonical -> "canonical"
        OwnEdited -> "edited"
        OwnNew -> "new"

instance FromJSON VizOwnership where
    parseJSON = withText "VizOwnership" $ \case
        "canonical" -> pure OwnCanonical
        "edited" -> pure OwnEdited
        "new" -> pure OwnNew
        _ -> fail "ownership: expected canonical, edited or new"

data VizSourceResult = VizSourceResult
    { vsSource :: Text
    , vsOwnership :: VizOwnership
    , vsMessage :: Text
    , vsDataExpr :: Text
    , vsCellHash :: Maybe Text
    , vsSpec :: Maybe VizSpec
    , vsParsedData :: Maybe ChartDataExpr
    , vsAdvice :: [ChartAdvice]
    }
    deriving (Eq, Show)

instance ToJSON VizSourceResult where
    toJSON r =
        object
            ( [ "vsSource" .= vsSource r
              , "vsOwnership" .= vsOwnership r
              , "vsMessage" .= vsMessage r
              , "vsDataExpr" .= vsDataExpr r
              , "vsCellHash" .= vsCellHash r
              ]
                ++ catMaybes
                    [ ("vsSpec" .=) <$> vsSpec r
                    , ("vsParsedData" .=) <$> vsParsedData r
                    , if null (vsAdvice r) then Nothing else Just ("vsAdvice" .= vsAdvice r)
                    ]
            )

instance FromJSON VizSourceResult where
    parseJSON = withObject "VizSourceResult" $ \o ->
        VizSourceResult
            <$> o .: "vsSource"
            <*> o .: "vsOwnership"
            <*> o .: "vsMessage"
            <*> o .: "vsDataExpr"
            <*> o .:? "vsCellHash"
            <*> o .:? "vsSpec"
            <*> o .:? "vsParsedData"
            <*> o .:? "vsAdvice" .!= []
