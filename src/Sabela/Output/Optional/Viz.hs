{-# LANGUAGE OverloadedStrings #-}

{- | Charts in a session that has the dataframe package: the library's own
web chart (typed or untyped) displays itself through the notebook's chart
runtime, carrying its Vega-Lite, and a frame can be asked for its columns.
Offered after the dataframe block; a dataframe too old to have the chart
builder loses only this.
-}
module Sabela.Output.Optional.Viz (
    vizChartDefs,
    vizChartDefsLegacy,
    vizProfileDefs,
) where

import Data.Text (Text)
import qualified Data.Text as T

vizChartDefs :: Text
vizChartDefs = vizChartDefsWith "DataFrame.JSON"

vizChartDefsLegacy :: Text
vizChartDefsLegacy = vizChartDefsWith "Data.Aeson"

vizChartDefsWith :: Text -> Text
vizChartDefsWith jsonMod =
    T.unlines
        [ ":{"
        , "import qualified " <> jsonMod <> " as SabelaJson"
        , "import qualified Data.ByteString.Lazy.Char8 as SabelaBLC"
        , "import qualified DataFrame.Display.Web.Chart as SabelaChart"
        , "import qualified DataFrame.Display.Web.Chart.Typed as SabelaChartT"
        , "import qualified Data.List as SabelaList"
        , ":}"
        , ":{"
        , "_sabelaJsonDoc :: SabelaJson.Value -> SabelaBase.String"
        , "_sabelaJsonDoc v ="
        , "    SabelaBase.concatMap"
        , "        (\\c -> if c SabelaBase.== '<' then \"\\\\u003c\" else [c])"
        , "        (SabelaBLC.unpack (SabelaJson.encode v))"
        , "_sabelaChartMarkup :: SabelaBase.String -> SabelaJson.Value -> SabelaBase.String"
        , "_sabelaChartMarkup cid vl ="
        , "    \"<div class=\\\"sabela-viz\\\" data-cell-id=\\\"\" SabelaBase.++ cid"
        , "        SabelaBase.++ \"\\\"><script type=\\\"application/json\\\" class=\\\"sabela-viz-spec\\\">{\\\"v\\\":2,\\\"vegaLite\\\":\""
        , "        SabelaBase.++ _sabelaJsonDoc vl"
        , "        SabelaBase.++ \"}</script><div class=\\\"sabela-viz-view\\\"></div></div>\""
        , "_sabelaShowChart :: SabelaJson.Value -> SabelaBase.IO ()"
        , "_sabelaShowChart vl ="
        , "    SabelaIORef.readIORef _sabelaCellIdRef SabelaBase.>>= \\cid ->"
        , "        display (html (_sabelaVizHtml (_sabelaChartMarkup cid vl)))"
        , "instance Display SabelaChart.Chart where"
        , "    display c = _sabelaShowChart (SabelaChart.toVegaSpec c)"
        , "instance Display (SabelaChartT.Chart cols) where"
        , "    display c = _sabelaShowChart (SabelaChartT.toVegaSpec c)"
        , "class SabelaFrameLike f where"
        , "    _sabelaFrameOf :: f -> SabelaDF.DataFrame"
        , "instance SabelaFrameLike SabelaDF.DataFrame where"
        , "    _sabelaFrameOf = SabelaBase.id"
        , "instance SabelaFrameLike (SabelaDFTyped.TypedDataFrame cols) where"
        , "    _sabelaFrameOf = SabelaDFTyped.thaw"
        , "_sabelaColumnsJson :: (SabelaFrameLike f) => f -> SabelaBase.String"
        , "_sabelaColumnsJson f ="
        , "    let df = _sabelaFrameOf f"
        , "     in _sabelaJsonDoc"
        , "            ( SabelaJson.toJSON"
        , "                [ [SabelaDFText.unpack n, t]"
        , "                | (n, t) <- SabelaBase.zip (SabelaDF.columnNames df) (_sabelaDFTypes df)"
        , "                ]"
        , "            )"
        , ":}"
        ]

{- | What a builder needs to choose columns well, beyond their names: how
many rows the frame has, and for each column how many different values and
how many blanks it holds, with a few values to look at. Counted over the
first rows only, so a large frame answers as fast as a small one; the reply
says how many rows that was. Given key columns, it also counts the different
combinations of them, which is what tells a join how rows will pair up.
-}
vizProfileDefs :: Text
vizProfileDefs =
    T.unlines
        [ ":{"
        , "_sabelaProfileCap :: SabelaBase.Int"
        , "_sabelaProfileCap = 5000"
        , "_sabelaDistinct :: [SabelaBase.String] -> SabelaBase.Int"
        , "_sabelaDistinct = SabelaBase.length SabelaBase.. SabelaList.group SabelaBase.. SabelaList.sort"
        , "_sabelaProfileJson :: (SabelaFrameLike f) => [SabelaBase.String] -> f -> SabelaBase.String"
        , "_sabelaProfileJson keys f ="
        , "    let df = _sabelaFrameOf f"
        , "        names = SabelaBase.map SabelaDFText.unpack (SabelaDF.columnNames df)"
        , "        rows ="
        , "            SabelaBase.map"
        , "                (SabelaBase.map (\\cell -> case cell of (_, v) -> SabelaBase.show v))"
        , "                (SabelaDF.toRowList (SabelaDF.take _sabelaProfileCap df))"
        , "        cols = SabelaList.transpose rows"
        , "        blank v = SabelaBase.null v SabelaBase.|| v SabelaBase.== ['\"', '\"'] SabelaBase.|| v SabelaBase.== ['N','o','t','h','i','n','g']"
        , "        keyIdx = [i | k <- keys, SabelaBase.Just i <- [SabelaList.elemIndex k names]]"
        , "        keyRows = [SabelaBase.concatMap (\\i -> (r SabelaBase.!! i) SabelaBase.++ ['\\0']) keyIdx | r <- rows]"
        , "     in _sabelaJsonDoc"
        , "            ( SabelaJson.toJSON"
        , "                [ SabelaJson.toJSON (case SabelaDF.dimensions df of (n, _) -> n)"
        , "                , SabelaJson.toJSON (SabelaBase.length rows)"
        , "                , SabelaJson.toJSON names"
        , "                , SabelaJson.toJSON (_sabelaDFTypes df)"
        , "                , SabelaJson.toJSON (SabelaBase.map _sabelaDistinct cols)"
        , "                , SabelaJson.toJSON (SabelaBase.map (SabelaBase.length SabelaBase.. SabelaBase.filter blank) cols)"
        , "                , SabelaJson.toJSON (SabelaBase.map (SabelaBase.take 8 SabelaBase.. SabelaList.nub SabelaBase.. SabelaBase.take 40) cols)"
        , "                , if SabelaBase.null keyIdx then SabelaJson.Null else SabelaJson.toJSON (_sabelaDistinct keyRows)"
        , "                ]"
        , "            )"
        , ":}"
        , ":{"
        , "_sabelaValuesJson :: (SabelaFrameLike f) => SabelaBase.String -> SabelaBase.String -> f -> SabelaBase.String"
        , "_sabelaValuesJson col by f ="
        , "    let df = _sabelaFrameOf f"
        , "        names = SabelaBase.map SabelaDFText.unpack (SabelaDF.columnNames df)"
        , "        rows ="
        , "            SabelaBase.map"
        , "                (SabelaBase.map (\\cell -> case cell of (_, v) -> SabelaBase.show v))"
        , "                (SabelaDF.toRowList (SabelaDF.take 50000 df))"
        , "        num s = case (SabelaBase.reads s :: [(SabelaBase.Double, SabelaBase.String)]) of"
        , "            [(d, _)] -> d"
        , "            _ -> 0"
        , "        measure r = case SabelaList.elemIndex by names of"
        , "            SabelaBase.Just j -> num (r SabelaBase.!! j)"
        , "            SabelaBase.Nothing -> 0"
        , "        pairs = case SabelaList.elemIndex col names of"
        , "            SabelaBase.Just i -> [(r SabelaBase.!! i, measure r) | r <- rows]"
        , "            SabelaBase.Nothing -> []"
        , "        groups ="
        , "            [ (v, SabelaBase.length g, SabelaBase.sum (SabelaBase.map (\\(_, m) -> m) g))"
        , "            | g@((v, _) : _) <- SabelaList.groupBy (\\(a, _) (b, _) -> a SabelaBase.== b) (SabelaList.sortOn (\\(k, _) -> k) pairs)"
        , "            ]"
        , "        ranked = SabelaBase.reverse (SabelaList.sortOn (\\(_, n, t) -> (t, n)) groups)"
        , "     in _sabelaJsonDoc"
        , "            ( SabelaJson.toJSON"
        , "                [ SabelaJson.toJSON (SabelaBase.length groups)"
        , "                , SabelaJson.toJSON [[SabelaJson.toJSON v, SabelaJson.toJSON n, SabelaJson.toJSON t] | (v, n, t) <- SabelaBase.take 400 ranked]"
        , "                ]"
        , "            )"
        , ":}"
        ]
