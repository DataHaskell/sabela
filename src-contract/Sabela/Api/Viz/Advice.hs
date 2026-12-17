{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

{- | Pure, data-only chart advice rules shared between the Design panel and @siza@.
Produces structured advice notes (poor mark fit, aggregation over repeated keys,
and mark-switch aggregation changes) with zero DOM coupling.
-}
module Sabela.Api.Viz.Advice (
    AdviceAction (..),
    ChartAdvice (..),
    markAdvice,
    aggregateAdvice,
    typeChangeAdvice,
    chartAdviceFor,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.List (find, sortOn)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Sabela.Api.Viz.Role
import Sabela.Api.Viz.Spec (Enc (..), VizLayer (..), VizSpec (..))

data AdviceAction
    = ActColorBy !Text
    | ActOpenFilter !Text
    deriving (Eq, Generic, Show)

instance ToJSON AdviceAction where
    toJSON (ActColorBy col) = object ["kind" .= ("colorBy" :: Text), "column" .= col]
    toJSON (ActOpenFilter col) = object ["kind" .= ("openFilter" :: Text), "column" .= col]

instance FromJSON AdviceAction where
    parseJSON = withObject "AdviceAction" $ \o -> do
        kind <- o .: "kind"
        case (kind :: Text) of
            "colorBy" -> ActColorBy <$> o .: "column"
            "openFilter" -> ActOpenFilter <$> o .: "column"
            other -> fail ("unknown advice action: " <> T.unpack other)

data ChartAdvice = ChartAdvice
    { caKind :: !Text
    , caMessage :: !Text
    , caActions :: ![AdviceAction]
    }
    deriving (Eq, Generic, Show)

instance ToJSON ChartAdvice where
    toJSON a =
        object
            [ "kind" .= caKind a
            , "message" .= caMessage a
            , "actions" .= caActions a
            ]

instance FromJSON ChartAdvice where
    parseJSON = withObject "ChartAdvice" $ \o ->
        ChartAdvice <$> o .: "kind" <*> o .: "message" <*> o .: "actions"

channelEnc :: Text -> VizSpec -> Maybe Enc
channelEnc ch spec = case lookup ch (vlChannels (vsBase spec)) of
    Just (e : _) -> Just e
    _ -> Nothing

specFields :: VizSpec -> [Text]
specFields spec =
    [ encField e
    | (_, es) <- vlChannels (vsBase spec)
    , e <- es
    , encField e /= "*"
    ]

markAdvice :: [ColumnProfile] -> VizSpec -> Maybe ChartAdvice
markAdvice cols spec = do
    let m = fromMaybe "" (vlMark (vsBase spec))
        pie = m == "arc"
    xEnc <- channelEnc (if pie then "color" else "x") spec
    xCol <- find ((== encField xEnc) . cpName) cols
    d <- cpDistinct xCol
    let role = columnRole xCol
    if pie && d > 12
        then
            Just $
                ChartAdvice
                    "mark"
                    ( "A pie with "
                        <> T.pack (show d)
                        <> " slices is hard to read. Bars compare "
                        <> cpName xCol
                        <> " better."
                    )
                    []
        else
            if m == "boxplot" && not (repeats xCol)
                then
                    Just $
                        ChartAdvice
                            "mark"
                            ( "A box plot shows how values spread within each group, and here each "
                                <> cpName xCol
                                <> " has one row, so every box is a single line."
                            )
                            []
                else
                    if (m == "line" || m == "area") && role /= RoleTime && not (isNumericColumn xCol)
                        then
                            Just $
                                ChartAdvice
                                    "mark"
                                    ( "A line suggests an order from left to right, and "
                                        <> cpName xCol
                                        <> " has none. Bars compare its values without implying one."
                                    )
                                    []
                        else Nothing

aggregateAdvice :: [ColumnProfile] -> VizSpec -> Maybe ChartAdvice
aggregateAdvice cols spec = do
    let m = fromMaybe "" (vlMark (vsBase spec))
        pie = m == "arc"
    yEnc <- channelEnc (if pie then "theta" else "y") spec
    agg <- encAggregate yEnc
    if agg == "count" || encField yEnc == "*" then Nothing else Just ()
    xEnc <- channelEnc (if pie then "color" else "x") spec
    xCol <- find ((== encField xEnc) . cpName) cols
    d <- cpDistinct xCol
    if cpSampled xCol <= 0 || d <= 0 || not (repeats xCol) then Nothing else Just ()
    let per =
            round
                (fromIntegral (max (cpRows xCol) (cpSampled xCol)) / fromIntegral d :: Double) ::
                Int
        shown = S.fromList (specFields spec)
        splits =
            sortOn
                (Down . fromMaybe 0 . cpDistinct)
                [ c
                | c <- cols
                , columnRole c `elem` [RoleCategory, RoleLabel]
                , not (S.member (cpName c) shown)
                , fromMaybe 0 (cpDistinct c) > 1
                ]
        mSplit = case splits of
            (s : _) -> Just s
            [] -> Nothing
        verb = case agg of
            "sum" -> "adds up"
            "mean" -> "averages"
            "median" -> "takes the middle of"
            other -> "combines (" <> other <> ")"
        msg =
            "Each "
                <> cpName xCol
                <> " "
                <> verb
                <> " about "
                <> T.pack (show per)
                <> " rows of "
                <> encField yEnc
                <> maybe
                    "."
                    ( \s ->
                        ", one for each "
                            <> cpName s
                            <> ". If some of those rows are already totals of others, the result counts them twice."
                    )
                    mSplit
        actions = case mSplit of
            Nothing -> []
            Just s ->
                let canColor =
                        not pie
                            && isNothing (channelEnc "color" spec)
                            && fromMaybe 99 (cpDistinct s) <= 12
                    readable = fromMaybe s (bestLabel splits)
                 in [ActColorBy (cpName s) | canColor] ++ [ActOpenFilter (cpName readable)]
    pure (ChartAdvice "aggregate" msg actions)

typeChangeAdvice :: VizSpec -> VizSpec -> Maybe ChartAdvice
typeChangeAdvice before after = do
    y0 <-
        channelEnc
            (if vlMark (vsBase before) == Just "arc" then "theta" else "y")
            before
    y1 <-
        channelEnc (if vlMark (vsBase after) == Just "arc" then "theta" else "y") after
    if encField y0 /= encField y1 || encAggregate y0 == encAggregate y1
        then Nothing
        else
            let markName = fromMaybe "Chart" (vlMark (vsBase after))
             in case (encAggregate y0, encAggregate y1) of
                    (Just a0, Nothing) ->
                        Just $
                            ChartAdvice
                                "typeChange"
                                ( markName
                                    <> " draws every row, so "
                                    <> encField y1
                                    <> " is no longer combined ("
                                    <> a0
                                    <> ")."
                                )
                                []
                    (Nothing, Just a1) ->
                        Just $
                            ChartAdvice
                                "typeChange"
                                ( markName
                                    <> " draws one mark per group, so "
                                    <> encField y1
                                    <> " is now combined ("
                                    <> a1
                                    <> ")."
                                )
                                []
                    _ -> Nothing

chartAdviceFor :: [ColumnProfile] -> VizSpec -> [ChartAdvice]
chartAdviceFor cols spec =
    catMaybes [markAdvice cols spec, aggregateAdvice cols spec]
