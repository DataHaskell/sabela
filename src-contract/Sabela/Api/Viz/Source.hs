{-# LANGUAGE OverloadedStrings #-}

{- | The canonical cell for a chart spec, and the ownership rule built on it:
a cell is the builder's to rewrite exactly when its text is what the builder
would write for the spec its output carries. The cell is ordinary
@dataframe@ code (DataFrame.Typed plus the library's own web chart builder),
so it runs unchanged outside Sabela. Nothing here parses Haskell; the
template is fixed, so equality is the whole test.
-}
module Sabela.Api.Viz.Source (
    specToSource,
    specToSourceWithImports,
    missingVizImports,
    dataExprOf,
    chartOperand,
    normaliseSource,
    ownership,
    specFromOutput,
    vizImports,
) where

import Data.Aeson (Value (..), decodeStrict')
import qualified Data.Aeson.KeyMap as KM
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Sabela.Api.Viz
import Sabela.Api.Viz.FromVegaLite (fromVegaLite)

vizImports :: [Text]
vizImports =
    [ "import qualified DataFrame.Typed as DT"
    , "import qualified DataFrame.Display.Web.Chart.Typed as C"
    , "import DataFrame ((|>))"
    ]

{- | The cell text for a spec over a data expression, with steps in a fixed
order so the same spec always prints the same way:

> C.chart orders
>   |> C.mark C.Bar
>   |> C.enc C.X (DT.col @"city")
>   |> C.enc C.Y (DT.col @"revenue")
>   |> C.aggregateOn C.Y C.Sum
>   |> C.title "Revenue by city"
-}
specToSource :: Text -> VizSpec -> Text
specToSource = specToSourceWithImports vizImports

-- | Like 'specToSource', but prepends only the requested import lines.
specToSourceWithImports :: [Text] -> Text -> VizSpec -> Text
specToSourceWithImports imports dataExpr s =
    T.unlines (if null imports then body else imports ++ [""] ++ body)
  where
    d = T.strip dataExpr
    body
        | null (vsLayers s) = chain (0 :: Int) (layerSteps d (vsBase s) ++ chartSteps s)
        | otherwise =
            ["C.layer"]
                ++ zipWith
                    ( \i l ->
                        (if i == (0 :: Int) then "  [ " else "  , ")
                            <> T.intercalate " |> " (layerSteps d l)
                    )
                    [0 ..]
                    (vsBase s : vsLayers s)
                ++ ["  ]"]
                ++ map ("  |> " <>) (chartSteps s)
    chain _ (first : rest) = first : map ("  |> " <>) rest
    chain _ [] = []

-- | A layer: the data, its mark, then its channels in a fixed order.
layerSteps :: Text -> VizLayer -> [Text]
layerSteps d l =
    ("C.chart " <> d)
        : catMaybes [("C.mark C." <>) <$> (vlMark l >>= markCon)]
        ++ concatMap channelSteps (orderChannels (vlChannels l))

markCon :: Text -> Maybe Text
markCon m = case m of
    "bar" -> Just "Bar"
    "line" -> Just "Line"
    "point" -> Just "Point"
    "area" -> Just "Area"
    "arc" -> Just "Arc"
    "rect" -> Just "Rect"
    "circle" -> Just "Circle"
    "square" -> Just "Square"
    "tick" -> Just "Tick"
    "rule" -> Just "Rule"
    "boxplot" -> Just "Boxplot"
    "text" -> Just "Text"
    _ -> Nothing

aggCon :: Text -> Maybe Text
aggCon a = case a of
    "sum" -> Just "Sum"
    "mean" -> Just "Mean"
    "median" -> Just "Median"
    "min" -> Just "Min"
    "max" -> Just "Max"
    "count" -> Just "Count"
    "distinct" -> Just "Distinct"
    _ -> Nothing

typeCon :: Text -> Maybe Text
typeCon t = case t of
    "quantitative" -> Just "Quantitative"
    "nominal" -> Just "Nominal"
    "ordinal" -> Just "Ordinal"
    "temporal" -> Just "Temporal"
    _ -> Nothing

{- | A channel's steps: the encoding, then its aggregate, bin and scale as the
builder spells them. Options the builder has no word for are left out.
-}
channelSteps :: (Text, [Enc]) -> [Text]
channelSteps (_, []) = []
channelSteps (ch, e : _) = case channelCon ch of
    Nothing -> []
    Just con ->
        let chan = "C." <> con
            column = "(DT.col @" <> lit (encField e) <> ")"
            encStep = case encType e >>= typeCon of
                Just ty -> "C.encAs " <> chan <> " " <> column <> " C." <> ty
                Nothing -> "C.enc " <> chan <> " " <> column
         in catMaybes
                [ if encField e == "*" then Nothing else Just encStep
                , (\a -> "C.aggregateOn " <> chan <> " C." <> a) <$> (encAggregate e >>= aggCon)
                , case encBin e of
                    Just _ | ch == "x" -> Just "C.binX"
                    Just _ | ch == "y" -> Just "C.binY"
                    _ -> Nothing
                , case encScale e of
                    Just "log" -> Just ("C.logScale " <> chan)
                    _ -> Nothing
                , (\z -> "C.includeZero " <> chan <> (if z then " True" else " False"))
                    <$> encZero e
                ]

channelCon :: Text -> Maybe Text
channelCon ch = case ch of
    "x" -> Just "X"
    "y" -> Just "Y"
    "color" -> Just "Color"
    "size" -> Just "Size"
    "shape" -> Just "Shape"
    "opacity" -> Just "Opacity"
    "theta" -> Just "Theta"
    "row" -> Just "Row"
    "column" -> Just "Column"
    "tooltip" -> Just "Tooltip"
    _ -> Nothing

-- | Title and size, after the layers.
chartSteps :: VizSpec -> [Text]
chartSteps s =
    catMaybes
        [ ("C.title " <>) . lit <$> vsTitle s
        , case (vsWidth s, vsHeight s) of
            (Nothing, Nothing) -> Nothing
            (w, h) ->
                Just ("C.size " <> tshow (fromMaybe 600 w) <> " " <> tshow (fromMaybe 400 h))
        ]

lit :: Text -> Text
lit = T.pack . show . T.unpack

tshow :: (Show a) => a -> Text
tshow = T.pack . show

-- | The data expression of a canonical cell: what follows the first @C.chart@.
dataExprOf :: Text -> Maybe Text
dataExprOf src =
    case mapMaybe fromLine (T.lines src) of
        (e : _) | not (T.null e) -> Just e
        _ -> Nothing
  where
    fromLine l = do
        let (_, after) = T.breakOn "C.chart " l
        rest <- T.stripPrefix "C.chart " after
        pure (T.strip (chartOperand rest))

{- | The chart's data at the head of this text: a parenthesised expression
taken whole (a table with its filters, @(gdp |> DT.filterBy …)@), or else
the name up to the first step.
-}
chartOperand :: Text -> Text
chartOperand rest
    | "(" `T.isPrefixOf` rest = T.pack (balanced (0 :: Int) False (T.unpack rest))
    | otherwise = fst (T.breakOn " |>" rest)
  where
    balanced _ _ [] = []
    balanced n True ('\\' : c : cs) = '\\' : c : balanced n True cs
    balanced n inStr ('"' : cs) = '"' : balanced n (not inStr) cs
    balanced n True (c : cs) = c : balanced n True cs
    balanced n False ('(' : cs) = '(' : balanced (n + 1) False cs
    balanced n False (')' : cs)
        | n <= 1 = ")"
        | otherwise = ')' : balanced (n - 1) False cs
    balanced n False (c : cs) = c : balanced n False cs

-- | Returns the subset of 'vizImports' not already present in the given cell sources.
missingVizImports :: [Text] -> [Text]
missingVizImports sources =
    let existing = concatMap (map T.strip . T.lines) sources
     in filter (`notElem` existing) vizImports

-- | Text with trailing spaces and surrounding blank lines removed.
normaliseSource :: Text -> Text
normaliseSource = T.strip . T.unlines . map T.stripEnd . T.lines . T.replace "\r\n" "\n"

-- | Strip canonical 'vizImports' lines so ownership ignores deduplicated imports.
stripVizImports :: Text -> Text
stripVizImports =
    normaliseSource . T.unlines . filter ((`notElem` vizImports) . T.strip) . T.lines

{- | Canonical when the cell reads exactly as the spec prints (with all or a
deduplicated subset of 'vizImports'); edited otherwise.
-}
ownership :: VizSpec -> Text -> VizOwnership
ownership spec cellSource = case dataExprOf cellSource of
    Nothing -> OwnEdited
    Just d
        | stripVizImports cellSource == stripVizImports (specToSource d spec) ->
            OwnCanonical
        | otherwise -> OwnEdited

-- | The spec a chart output carries: the Vega-Lite in its JSON block, read back.
specFromOutput :: Text -> Maybe VizSpec
specFromOutput html = do
    let (_, after) = T.breakOn marker html
    rest <- T.stripPrefix marker after
    let json = fst (T.breakOn "</script>" rest)
    Object o <- decodeStrict' (TE.encodeUtf8 json)
    vl <- KM.lookup "vegaLite" o
    fromVegaLite vl
  where
    marker = "class=\"sabela-viz-spec\">"
