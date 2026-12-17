{-# LANGUAGE OverloadedStrings #-}

{- | Pure default-spec and mark-refitting rules for charts.
Given a table's column profiles and optional mark, computes a clean 'VizSpec'
and refits auto-chosen shelves when the user switches chart marks.
-}
module Sabela.Api.Viz.Default (
    shelfKeys,
    defaultSpecFor,
    refitForMark,
    fitPieShelves,
    fitScatterAxes,
) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import Sabela.Api.Viz.Role
import Sabela.Api.Viz.Spec (Enc (..), VizLayer (..), VizSpec (..))
import Sabela.Api.Viz.Vocab (orderChannels)

shelfKeys :: [Text]
shelfKeys = ["x", "y", "color", "size", "column", "tooltip"]

plainEnc :: Text -> Enc
plainEnc f = Enc f Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

countRowsEnc :: Enc
countRowsEnc = (plainEnc "*"){encAggregate = Just "count"}

emptySpec :: Text -> VizSpec
emptySpec m = VizSpec (VizLayer (Just m) []) [] Nothing Nothing Nothing Nothing

defaultAxes :: [ColumnProfile] -> Maybe Text -> [Text] -> Set Text -> VizSpec
defaultAxes cols mMark pairNames taken
    | Nothing <- mMark
    , [Just p0, Just p1] <- pairCols =
        setChannels
            "point"
            ( [("x", [plainEnc (cpName p1)]), ("y", [plainEnc (cpName p0)])]
                ++ maybe [] (\l -> [("tooltip", [plainEnc (cpName l)])]) mLabel
            )
    | m == "point"
    , (m0 : m1 : _) <- measures =
        setChannels
            m
            ( [("x", [plainEnc (cpName m0)]), ("y", [plainEnc (cpName m1)])]
                ++ maybe [] (\l -> [("tooltip", [plainEnc (cpName l)])]) mLabel
            )
    | m == "boxplot"
    , (m0 : _) <- measures
    , (g0 : _) <- groupsUpTo 30 cats =
        setChannels m [("x", [plainEnc (cpName g0)]), ("y", [plainEnc (cpName m0)])]
    | otherwise =
        let xCh = maybe [] (\xc -> [("x", [plainEnc (cpName xc)])]) mXc
            yEnc = case mYc of
                Just yc ->
                    (plainEnc (cpName yc)){encAggregate = if combine then Just "sum" else Nothing}
                Nothing -> countRowsEnc
            cCh = maybe [] (\s -> [("color", [plainEnc (cpName s)])]) mSeries
         in setChannels m (xCh ++ [("y", [yEnc])] ++ cCh)
  where
    by r = filter ((== r) . columnRole) cols
    times = by RoleTime
    cats = by RoleCategory
    labels = by RoleLabel
    ids = by RoleIdentifier
    measures =
        filter (\c -> not (S.member (cpName c) taken)) (headlineFirst (by RoleMeasure))
    m = fromMaybe (if null times then "bar" else "line") mMark
    mLabel = bestLabel labels
    pairCols = map (\n -> find ((== n) . cpName) measures) pairNames
    fewSlices =
        listToMaybe (groupsUpTo 12 cats)
            <|> (mLabel >>= \l -> if fromMaybe 99 (cpDistinct l) <= 12 then Just l else Nothing)
    mXc =
        (if m == "arc" then fewSlices else Nothing)
            <|> listToMaybe times
            <|> listToMaybe (groupsUpTo 50 cats)
            <|> mLabel
            <|> listToMaybe cats
            <|> listToMaybe ids
            <|> listToMaybe (drop 1 measures)
    mYc = find (\c -> Just (cpName c) /= (cpName <$> mXc)) measures
    rowMarks = m `elem` ["point", "tick", "boxplot"]
    combine = m == "arc" || (maybe False repeats mXc && not rowMarks)
    lineLike = m == "line" || m == "area"
    mSeries =
        if lineLike && maybe False repeats mXc
            then case listToMaybe (groupsUpTo 12 cats) of
                Just s | Just (cpName s) /= (cpName <$> mXc) -> Just s
                _ -> Nothing
            else Nothing

defaultSpecFor :: [ColumnProfile] -> Maybe Text -> [Text] -> VizSpec
defaultSpecFor cols mMark pairNames =
    fitScatterAxes cols (fitPieShelves (defaultAxes cols mMark pairNames S.empty))

refitForMark :: VizSpec -> Text -> [ColumnProfile] -> Set Text -> VizSpec
refitForMark spec targetMark cols autoKeys =
    fitScatterAxes cols (fitPieShelves merged)
  where
    baseChs = unpieChannels (vlMark (vsBase spec)) (vlChannels (vsBase spec))
    placedFields =
        S.fromList
            [ encField e
            | (k, es) <- baseChs
            , k `elem` shelfKeys
            , not (S.member k autoKeys)
            , e <- es
            ]
    freshChs = vlChannels (vsBase (defaultAxes cols (Just targetMark) [] placedFields))
    pickKey k =
        if not (S.member k autoKeys)
            then lookup k baseChs
            else lookup k freshChs
    chosen = [(k, es) | k <- shelfKeys, Just es <- [pickKey k], not (null es)]
    merged =
        spec
            { vsBase = VizLayer (Just targetMark) (orderChannels chosen)
            }

unpieChannels :: Maybe Text -> [(Text, [Enc])] -> [(Text, [Enc])]
unpieChannels (Just "arc") chs =
    [ (remap k, es)
    | (k, es) <- chs
    ]
  where
    remap "color" = "x"
    remap "theta" = "y"
    remap other = other
unpieChannels _ chs = chs

fitPieShelves :: VizSpec -> VizSpec
fitPieShelves spec =
    spec{vsBase = (vsBase spec){vlChannels = orderChannels chs'}}
  where
    base = vsBase spec
    chs = vlChannels base
    m = vlMark base
    chs'
        | m == Just "arc" =
            let mCol = lookup "color" chs <|> lookup "x" chs
                mTheta0 = lookup "theta" chs <|> lookup "y" chs
                theta1 = case mTheta0 of
                    Just (e : _) ->
                        let agg = case (mCol, encAggregate e) of
                                (Just _, Nothing) -> Just "sum"
                                (_, a) -> a
                         in [e{encAggregate = agg}]
                    _ -> [countRowsEnc]
                rest = filter (\(k, _) -> k `notElem` ["x", "y", "color", "theta"]) chs
             in maybe [] (\c -> [("color", c)]) mCol ++ [("theta", theta1)] ++ rest
        | otherwise =
            let mX = lookup "x" chs <|> lookup "color" chs
                mY = lookup "y" chs <|> lookup "theta" chs
                keepColor = isJust (lookup "x" chs)
                rest =
                    filter
                        ( \(k, _) ->
                            k
                                `notElem` (if keepColor then ["x", "y", "theta"] else ["x", "y", "color", "theta"])
                        )
                        chs
             in maybe [] (\x -> [("x", x)]) mX ++ maybe [] (\y -> [("y", y)]) mY ++ rest

fitScatterAxes :: [ColumnProfile] -> VizSpec -> VizSpec
fitScatterAxes cols spec =
    spec{vsBase = (vsBase spec){vlChannels = map adjust (vlChannels (vsBase spec))}}
  where
    isPoint = vlMark (vsBase spec) == Just "point"
    adjust (k, es)
        | k == "x" || k == "y" = (k, map adjustEnc es)
        | otherwise = (k, es)
    adjustEnc e =
        let mCol = find ((== encField e) . cpName) cols
            numeric =
                isJust (encAggregate e)
                    || maybe False (\c -> cpType c == Just "quantitative" || isNumericColumn c) mCol
         in if isPoint && numeric && isNothing (encBin e)
                then e{encZero = Just False}
                else
                    if encZero e == Just False && not isPoint
                        then e{encZero = Nothing}
                        else e

setChannels :: Text -> [(Text, [Enc])] -> VizSpec
setChannels m chs =
    (emptySpec m){vsBase = VizLayer (Just m) (orderChannels chs)}
