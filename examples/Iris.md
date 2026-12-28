# Iris Classification with a Decision Tree

## Loading the data

The Iris dataset is stored as a Parquet file. Each row is one flower with four
`Double` measurements and a `variety` label.

```haskell
-- cabal: build-depends: dataframe == 3.10.0.0, dataframe-learn, dataframe-viz, text, random, vector, containers
-- cabal: default-extensions: OverloadedStrings, TypeApplications, ScopedTypeVariables

import qualified DataFrame as D
import DataFrame ((|>))

df <- D.readParquet "./examples/data/iris.parquet"

df |> D.take 5
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="293#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["sepal.length","sepal.width","petal.length","petal.width","variety"],"types":["Double","Double","Double","Double","Text"],"rows":[["5.1","3.5","1.4","0.2","Setosa"],["4.9","3.0","1.4","0.2","Setosa"],["4.7","3.2","1.3","0.2","Setosa"],["4.6","3.1","1.5","0.2","Setosa"],["5.0","3.6","1.4","0.2","Setosa"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Looking at the data

Before modelling, it helps to know the shape and types of every column.

```haskell
import DataFrame.Expression.Operators

df |> D.describeColumns
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="295#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["Column Name","# Non-null Values","# Null Values","Type"],"types":["Text","Int","Int","Text"],"rows":[["variety","150","0","Text"],["petal.width","150","0","Double"],["petal.length","150","0","Double"],["sepal.width","150","0","Double"],["sepal.length","150","0","Double"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

A summary of the numeric columns shows the ranges each measurement spans.

```haskell
df |> D.summarize
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="297#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["Statistic","sepal.length","sepal.width","petal.length","petal.width"],"types":["Text","Double","Double","Double","Double"],"rows":[["Count","150.0","150.0","150.0","150.0"],["Mean","5.84","3.06","3.76","1.2"],["Minimum","4.3","2.0","1.0","0.1"],["25%","5.1","2.8","1.6","0.3"],["Median","5.8","3.0","4.35","1.3"],["75%","6.4","3.3","5.1","1.8"],["Max","7.9","4.4","6.9","2.5"],["StdDev","0.83","0.44","1.77","0.76"],["IQR","1.3","0.5","3.5","1.5"],["Skewness","0.31","0.32","-0.27","-0.1"]],"total":10}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Is the dataset balanced?

If classes are heavily imbalanced, accuracy can be misleading. Iris has 50 rows
per species, which we can check with `frequencies`.

```haskell
import qualified Data.Text as T

df |> D.frequencies (D.text "variety")
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="299#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["Statistic","Setosa","Versicolor","Virginica"],"types":["Text","Any","Any","Any"],"rows":[["Count","50","50","50"],["Percentage (%)","33.33%","33.33%","33.33%"]],"total":2}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Visualizing the classes

Before building a model, we can plot petal length against petal width to get a
sense of how hard the task is. That is, how separable the three varieties really are.
The dropdown switches between the petal and sepal measurements.

```haskell
import qualified DataFrame.Functions as F
import DataFrame.Monad

pType <- mkWidget (dropdown "feature" ["petal", "sepal"] "petal")

l = D.double (T.pack pType <> ".length")
w = D.double (T.pack pType <> ".width")

pts = D.columnAsList (F.lift2 (,) l w) df

varieties = D.columnAsList (D.text "variety") df

colourBy   = df |> D.derive "colourBy" (
                          F.recodeWithDefault (-1) [("Setosa", 0 :: Double),
                                                    ("Versicolor", 1),
                                                    ("Virginica", 2)] (F.text "variety"))
                    |> D.columnAsList (F.double "colourBy")

opts = defScatter
      { soAlpha   = 0.7
      , soRadius  = 5
      , soTitle   = "Iris: " <> pType <> " length vs " <> pType <> " width (colour = variety)"
      , soXLabel  = pType <> ".length"
      , soYLabel  = pType <> ".width"
      , soColorBy = colourBy
      }

sel <- mkWidget (scatterSelectWith "iris-petal-lasso" opts pts)
```

> <!-- scripths:mime text/plain -->
> <!-- MIME:text/html -->
> <div id='sw_301_feature'></div><script>/*sabela:runtime:widgets*/sabelaDropdown({elId:"sw_301_feature",cid:301,name:"feature",options:["petal","sepal"],value:"petal"});</script>
> <!-- MIME:text/html -->
> <div style='font-family:sans-serif'>
> <canvas id='sc_301_iris-petal-lasso' width='560' height='360' style='border:1px solid #e2e2ea;border-radius:6px;cursor:crosshair;max-width:100%;touch-action:none'></canvas>
> <div style='color:#889;font-size:11px;margin-top:5px'>drag to lasso-select &middot; scroll to zoom &middot; shift-drag to pan &middot; double-click to reset &middot; 150 points</div>
> <script>
> /*sabela:runtime:scatter*/
> sabelaScatter({elId:'sc_301_iris-petal-lasso',name:'iris-petal-lasso',cid:301,pts:[[1.4,0.2],[1.4,0.2],[1.3,0.2],[1.5,0.2],[1.4,0.2],[1.7,0.4],[1.4,0.3],[1.5,0.2],[1.4,0.2],[1.5,0.1],[1.5,0.2],[1.6,0.2],[1.4,0.1],[1.1,0.1],[1.2,0.2],[1.5,0.4],[1.3,0.4],[1.4,0.3],[1.7,0.3],[1.5,0.3],[1.7,0.2],[1.5,0.4],[1.0,0.2],[1.7,0.5],[1.9,0.2],[1.6,0.2],[1.6,0.4],[1.5,0.2],[1.4,0.2],[1.6,0.2],[1.6,0.2],[1.5,0.4],[1.5,0.1],[1.4,0.2],[1.5,0.2],[1.2,0.2],[1.3,0.2],[1.4,0.1],[1.3,0.2],[1.5,0.2],[1.3,0.3],[1.3,0.3],[1.3,0.2],[1.6,0.6],[1.9,0.4],[1.4,0.3],[1.6,0.2],[1.4,0.2],[1.5,0.2],[1.4,0.2],[4.7,1.4],[4.5,1.5],[4.9,1.5],[4.0,1.3],[4.6,1.5],[4.5,1.3],[4.7,1.6],[3.3,1.0],[4.6,1.3],[3.9,1.4],[3.5,1.0],[4.2,1.5],[4.0,1.0],[4.7,1.4],[3.6,1.3],[4.4,1.4],[4.5,1.5],[4.1,1.0],[4.5,1.5],[3.9,1.1],[4.8,1.8],[4.0,1.3],[4.9,1.5],[4.7,1.2],[4.3,1.3],[4.4,1.4],[4.8,1.4],[5.0,1.7],[4.5,1.5],[3.5,1.0],[3.8,1.1],[3.7,1.0],[3.9,1.2],[5.1,1.6],[4.5,1.5],[4.5,1.6],[4.7,1.5],[4.4,1.3],[4.1,1.3],[4.0,1.3],[4.4,1.2],[4.6,1.4],[4.0,1.2],[3.3,1.0],[4.2,1.3],[4.2,1.2],[4.2,1.3],[4.3,1.3],[3.0,1.1],[4.1,1.3],[6.0,2.5],[5.1,1.9],[5.9,2.1],[5.6,1.8],[5.8,2.2],[6.6,2.1],[4.5,1.7],[6.3,1.8],[5.8,1.8],[6.1,2.5],[5.1,2.0],[5.3,1.9],[5.5,2.1],[5.0,2.0],[5.1,2.4],[5.3,2.3],[5.5,1.8],[6.7,2.2],[6.9,2.3],[5.0,1.5],[5.7,2.3],[4.9,2.0],[6.7,2.0],[4.9,1.8],[5.7,2.1],[6.0,1.8],[4.8,1.8],[4.9,1.8],[5.6,2.1],[5.8,1.6],[6.1,1.9],[6.4,2.0],[5.6,2.2],[5.1,1.5],[5.6,1.4],[6.1,2.3],[5.6,2.4],[5.5,1.8],[4.8,1.8],[5.4,2.1],[5.6,2.4],[5.1,2.3],[5.1,1.9],[5.9,2.3],[5.7,2.5],[5.2,2.3],[5.0,1.9],[5.2,2.0],[5.4,2.3],[5.1,1.8],],sel:[],cval:[0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,1.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,2.0,],w:560,h:360,r:5.0,alpha:0.7,color:'#4a9eff',selColor:'#e3116c',title:'Iris: petal length vs petal width (colour = variety)',xlab:'petal.length',ylab:'petal.width',xb:null,yb:null,eq:false});
> </script>
> </div>

```haskell
import DataFrame.Operations.Subset (selectRows)

let chosen = selectRows sel df
let n      = D.nRows chosen

display $ md $ "**" ++ show n ++ "** of " ++ show (D.nRows df) ++ " flowers selected"
          ++ (if n == 0 then " — draw a lasso on the plot above to begin." else ":")

chosen
```

> <!-- scripths:mime text/plain -->
> <!-- MIME:text/markdown -->
> **0** of 150 flowers selected — draw a lasso on the plot above to begin.
> <!-- MIME:text/html -->
> <div class="sabela-grid" data-frame-slot="302#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["sepal.length","sepal.width","petal.length","petal.width","variety"],"types":["Double","Double","Double","Double","Text"],"rows":[],"total":0}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Feature engineering

Before splitting, we add a few derived features using the typed DataFrame API
(`DataFrame.Typed`). We `freeze` the untyped frame into a `TypedDataFrame`,
`derive` new columns with compile-time checks on names and types, and `thaw` it
back for the rest of the pipeline.

We add three features: petal area, sepal area, and petal aspect ratio
(length / width).

```haskell
import qualified DataFrame.Typed as DT
type IrisCols =
    '[ '("sepal.length", Double)
     , '("sepal.width",  Double)
     , '("petal.length", Double)
     , '("petal.width",  Double)
     , '("variety",      T.Text)
     ]

let tdf = either (error . T.unpack) id (DT.freezeWithError @IrisCols df)

let featured =
        DT.thaw $ tdf
            |> DT.derive @"petal.area"  (DT.col @"petal.length" * DT.col @"petal.width")
            |> DT.derive @"sepal.area"  (DT.col @"sepal.length" * DT.col @"sepal.width")
            |> DT.derive @"petal.ratio" (DT.col @"petal.length" / DT.col @"petal.width")

featured |> D.take 5
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="304#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["sepal.length","sepal.width","petal.length","petal.width","variety","petal.area","sepal.area","petal.ratio"],"types":["Double","Double","Double","Double","Text","Double","Double","Double"],"rows":[["5.1","3.5","1.4","0.2","Setosa","0.27999999999999997","17.849999999999998","6.999999999999999"],["4.9","3.0","1.4","0.2","Setosa","0.27999999999999997","14.700000000000001","6.999999999999999"],["4.7","3.2","1.3","0.2","Setosa","0.26","15.040000000000001","6.5"],["4.6","3.1","1.5","0.2","Setosa","0.30000000000000004","14.26","7.5"],["5.0","3.6","1.4","0.2","Setosa","0.27999999999999997","18.0","6.999999999999999"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

We can plot the new columns using the typed charting API
(`DataFrame.Display.Web.Chart.Typed`). We `freeze` `featured` with a schema
that includes the derived columns and reference them with `DT.col @"..."` so
typos or type mismatches fail at compile time. The scatter plot of petal area
vs. sepal area separates the three varieties more clearly, and the boxplot of
petal aspect ratio shows Setosa well separated from the other two.

```haskell
import qualified DataFrame.Display.Web.Chart.Typed as CT

let charted = featured
        |> D.rename "petal.area"  "petalArea"
        |> D.rename "sepal.area"  "sepalArea"
        |> D.rename "petal.ratio" "petalRatio"

type FeaturedCols =
    '[ '("sepal.length", Double)
     , '("sepal.width",  Double)
     , '("petal.length", Double)
     , '("petal.width",  Double)
     , '("variety",      T.Text)
     , '("petalArea",    Double)
     , '("sepalArea",    Double)
     , '("petalRatio",   Double)
     ]

let ftdf = either (error . T.unpack) id (DT.freezeWithError @FeaturedCols charted)

html $ CT.toHtml $
    CT.chart ftdf
        |> CT.mark CT.Point
        |> CT.enc CT.X     (DT.col @"petalArea")
        |> CT.enc CT.Y     (DT.col @"sepalArea")
        |> CT.enc CT.Color (DT.col @"variety")
        |> CT.title "Engineered features — petal area vs sepal area (colour = variety)"
```

> <!-- scripths:mime text/html -->
> <div id="chart_3e2cfdc253980e29"></div>
> <script>
> (function () {
>   function draw(vegaEmbed) {
>     vegaEmbed('#chart_3e2cfdc253980e29', {"$schema":"https://vega.github.io/schema/vega-lite/v5.json","data":{"values":[{"petalArea":0.27999999999999997,"sepalArea":17.849999999999998,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":14.700000000000001,"variety":"Setosa"},{"petalArea":0.26,"sepalArea":15.040000000000001,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":14.26,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":18.0,"variety":"Setosa"},{"petalArea":0.68,"sepalArea":21.060000000000002,"variety":"Setosa"},{"petalArea":0.42,"sepalArea":15.639999999999999,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":17.0,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":12.76,"variety":"Setosa"},{"petalArea":0.15000000000000002,"sepalArea":15.190000000000001,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":19.980000000000004,"variety":"Setosa"},{"petalArea":0.32000000000000006,"sepalArea":16.32,"variety":"Setosa"},{"petalArea":0.13999999999999999,"sepalArea":14.399999999999999,"variety":"Setosa"},{"petalArea":0.11000000000000001,"sepalArea":12.899999999999999,"variety":"Setosa"},{"petalArea":0.24,"sepalArea":23.2,"variety":"Setosa"},{"petalArea":0.6000000000000001,"sepalArea":25.080000000000002,"variety":"Setosa"},{"petalArea":0.52,"sepalArea":21.060000000000002,"variety":"Setosa"},{"petalArea":0.42,"sepalArea":17.849999999999998,"variety":"Setosa"},{"petalArea":0.51,"sepalArea":21.66,"variety":"Setosa"},{"petalArea":0.44999999999999996,"sepalArea":19.38,"variety":"Setosa"},{"petalArea":0.34,"sepalArea":18.36,"variety":"Setosa"},{"petalArea":0.6000000000000001,"sepalArea":18.87,"variety":"Setosa"},{"petalArea":0.2,"sepalArea":16.56,"variety":"Setosa"},{"petalArea":0.85,"sepalArea":16.83,"variety":"Setosa"},{"petalArea":0.38,"sepalArea":16.32,"variety":"Setosa"},{"petalArea":0.32000000000000006,"sepalArea":15.0,"variety":"Setosa"},{"petalArea":0.6400000000000001,"sepalArea":17.0,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":18.2,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":17.68,"variety":"Setosa"},{"petalArea":0.32000000000000006,"sepalArea":15.040000000000001,"variety":"Setosa"},{"petalArea":0.32000000000000006,"sepalArea":14.879999999999999,"variety":"Setosa"},{"petalArea":0.6000000000000001,"sepalArea":18.36,"variety":"Setosa"},{"petalArea":0.15000000000000002,"sepalArea":21.32,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":23.1,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":15.190000000000001,"variety":"Setosa"},{"petalArea":0.24,"sepalArea":16.0,"variety":"Setosa"},{"petalArea":0.26,"sepalArea":19.25,"variety":"Setosa"},{"petalArea":0.13999999999999999,"sepalArea":17.64,"variety":"Setosa"},{"petalArea":0.26,"sepalArea":13.200000000000001,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":17.34,"variety":"Setosa"},{"petalArea":0.39,"sepalArea":17.5,"variety":"Setosa"},{"petalArea":0.39,"sepalArea":10.35,"variety":"Setosa"},{"petalArea":0.26,"sepalArea":14.080000000000002,"variety":"Setosa"},{"petalArea":0.96,"sepalArea":17.5,"variety":"Setosa"},{"petalArea":0.76,"sepalArea":19.38,"variety":"Setosa"},{"petalArea":0.42,"sepalArea":14.399999999999999,"variety":"Setosa"},{"petalArea":0.32000000000000006,"sepalArea":19.38,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":14.719999999999999,"variety":"Setosa"},{"petalArea":0.30000000000000004,"sepalArea":19.61,"variety":"Setosa"},{"petalArea":0.27999999999999997,"sepalArea":16.5,"variety":"Setosa"},{"petalArea":6.58,"sepalArea":22.400000000000002,"variety":"Versicolor"},{"petalArea":6.75,"sepalArea":20.480000000000004,"variety":"Versicolor"},{"petalArea":7.3500000000000005,"sepalArea":21.39,"variety":"Versicolor"},{"petalArea":5.2,"sepalArea":12.649999999999999,"variety":"Versicolor"},{"petalArea":6.8999999999999995,"sepalArea":18.2,"variety":"Versicolor"},{"petalArea":5.8500000000000005,"sepalArea":15.959999999999999,"variety":"Versicolor"},{"petalArea":7.5200000000000005,"sepalArea":20.79,"variety":"Versicolor"},{"petalArea":3.3,"sepalArea":11.76,"variety":"Versicolor"},{"petalArea":5.9799999999999995,"sepalArea":19.139999999999997,"variety":"Versicolor"},{"petalArea":5.46,"sepalArea":14.040000000000001,"variety":"Versicolor"},{"petalArea":3.5,"sepalArea":10.0,"variety":"Versicolor"},{"petalArea":6.300000000000001,"sepalArea":17.700000000000003,"variety":"Versicolor"},{"petalArea":4.0,"sepalArea":13.200000000000001,"variety":"Versicolor"},{"petalArea":6.58,"sepalArea":17.689999999999998,"variety":"Versicolor"},{"petalArea":4.680000000000001,"sepalArea":16.24,"variety":"Versicolor"},{"petalArea":6.16,"sepalArea":20.77,"variety":"Versicolor"},{"petalArea":6.75,"sepalArea":16.799999999999997,"variety":"Versicolor"},{"petalArea":4.1,"sepalArea":15.66,"variety":"Versicolor"},{"petalArea":6.75,"sepalArea":13.640000000000002,"variety":"Versicolor"},{"petalArea":4.29,"sepalArea":14.0,"variety":"Versicolor"},{"petalArea":8.64,"sepalArea":18.880000000000003,"variety":"Versicolor"},{"petalArea":5.2,"sepalArea":17.08,"variety":"Versicolor"},{"petalArea":7.3500000000000005,"sepalArea":15.75,"variety":"Versicolor"},{"petalArea":5.64,"sepalArea":17.08,"variety":"Versicolor"},{"petalArea":5.59,"sepalArea":18.56,"variety":"Versicolor"},{"petalArea":6.16,"sepalArea":19.799999999999997,"variety":"Versicolor"},{"petalArea":6.72,"sepalArea":19.04,"variety":"Versicolor"},{"petalArea":8.5,"sepalArea":20.1,"variety":"Versicolor"},{"petalArea":6.75,"sepalArea":17.4,"variety":"Versicolor"},{"petalArea":3.5,"sepalArea":14.82,"variety":"Versicolor"},{"petalArea":4.18,"sepalArea":13.2,"variety":"Versicolor"},{"petalArea":3.7,"sepalArea":13.2,"variety":"Versicolor"},{"petalArea":4.68,"sepalArea":15.66,"variety":"Versicolor"},{"petalArea":8.16,"sepalArea":16.200000000000003,"variety":"Versicolor"},{"petalArea":6.75,"sepalArea":16.200000000000003,"variety":"Versicolor"},{"petalArea":7.2,"sepalArea":20.4,"variety":"Versicolor"},{"petalArea":7.050000000000001,"sepalArea":20.77,"variety":"Versicolor"},{"petalArea":5.720000000000001,"sepalArea":14.489999999999998,"variety":"Versicolor"},{"petalArea":5.33,"sepalArea":16.799999999999997,"variety":"Versicolor"},{"petalArea":5.2,"sepalArea":13.75,"variety":"Versicolor"},{"petalArea":5.28,"sepalArea":14.3,"variety":"Versicolor"},{"petalArea":6.4399999999999995,"sepalArea":18.299999999999997,"variety":"Versicolor"},{"petalArea":4.8,"sepalArea":15.08,"variety":"Versicolor"},{"petalArea":3.3,"sepalArea":11.5,"variety":"Versicolor"},{"petalArea":5.460000000000001,"sepalArea":15.12,"variety":"Versicolor"},{"petalArea":5.04,"sepalArea":17.1,"variety":"Versicolor"},{"petalArea":5.460000000000001,"sepalArea":16.53,"variety":"Versicolor"},{"petalArea":5.59,"sepalArea":17.98,"variety":"Versicolor"},{"petalArea":3.3000000000000003,"sepalArea":12.75,"variety":"Versicolor"},{"petalArea":5.33,"sepalArea":15.959999999999999,"variety":"Versicolor"},{"petalArea":15.0,"sepalArea":20.79,"variety":"Virginica"},{"petalArea":9.69,"sepalArea":15.66,"variety":"Virginica"},{"petalArea":12.39,"sepalArea":21.299999999999997,"variety":"Virginica"},{"petalArea":10.08,"sepalArea":18.27,"variety":"Virginica"},{"petalArea":12.76,"sepalArea":19.5,"variety":"Virginica"},{"petalArea":13.86,"sepalArea":22.799999999999997,"variety":"Virginica"},{"petalArea":7.6499999999999995,"sepalArea":12.25,"variety":"Virginica"},{"petalArea":11.34,"sepalArea":21.169999999999998,"variety":"Virginica"},{"petalArea":10.44,"sepalArea":16.75,"variety":"Virginica"},{"petalArea":15.25,"sepalArea":25.92,"variety":"Virginica"},{"petalArea":10.2,"sepalArea":20.8,"variety":"Virginica"},{"petalArea":10.069999999999999,"sepalArea":17.28,"variety":"Virginica"},{"petalArea":11.55,"sepalArea":20.4,"variety":"Virginica"},{"petalArea":10.0,"sepalArea":14.25,"variety":"Virginica"},{"petalArea":12.239999999999998,"sepalArea":16.24,"variety":"Virginica"},{"petalArea":12.19,"sepalArea":20.480000000000004,"variety":"Virginica"},{"petalArea":9.9,"sepalArea":19.5,"variety":"Virginica"},{"petalArea":14.740000000000002,"sepalArea":29.259999999999998,"variety":"Virginica"},{"petalArea":15.87,"sepalArea":20.02,"variety":"Virginica"},{"petalArea":7.5,"sepalArea":13.200000000000001,"variety":"Virginica"},{"petalArea":13.11,"sepalArea":22.080000000000002,"variety":"Virginica"},{"petalArea":9.8,"sepalArea":15.679999999999998,"variety":"Virginica"},{"petalArea":13.4,"sepalArea":21.56,"variety":"Virginica"},{"petalArea":8.82,"sepalArea":17.01,"variety":"Virginica"},{"petalArea":11.97,"sepalArea":22.11,"variety":"Virginica"},{"petalArea":10.8,"sepalArea":23.040000000000003,"variety":"Virginica"},{"petalArea":8.64,"sepalArea":17.36,"variety":"Virginica"},{"petalArea":8.82,"sepalArea":18.299999999999997,"variety":"Virginica"},{"petalArea":11.76,"sepalArea":17.919999999999998,"variety":"Virginica"},{"petalArea":9.28,"sepalArea":21.6,"variety":"Virginica"},{"petalArea":11.589999999999998,"sepalArea":20.72,"variety":"Virginica"},{"petalArea":12.8,"sepalArea":30.02,"variety":"Virginica"},{"petalArea":12.32,"sepalArea":17.919999999999998,"variety":"Virginica"},{"petalArea":7.6499999999999995,"sepalArea":17.639999999999997,"variety":"Virginica"},{"petalArea":7.839999999999999,"sepalArea":15.86,"variety":"Virginica"},{"petalArea":14.029999999999998,"sepalArea":23.1,"variety":"Virginica"},{"petalArea":13.44,"sepalArea":21.419999999999998,"variety":"Virginica"},{"petalArea":9.9,"sepalArea":19.840000000000003,"variety":"Virginica"},{"petalArea":8.64,"sepalArea":18.0,"variety":"Virginica"},{"petalArea":11.340000000000002,"sepalArea":21.39,"variety":"Virginica"},{"petalArea":13.44,"sepalArea":20.77,"variety":"Virginica"},{"petalArea":11.729999999999999,"sepalArea":21.39,"variety":"Virginica"},{"petalArea":9.69,"sepalArea":15.66,"variety":"Virginica"},{"petalArea":13.57,"sepalArea":21.76,"variety":"Virginica"},{"petalArea":14.25,"sepalArea":22.11,"variety":"Virginica"},{"petalArea":11.959999999999999,"sepalArea":20.1,"variety":"Virginica"},{"petalArea":9.5,"sepalArea":15.75,"variety":"Virginica"},{"petalArea":10.4,"sepalArea":19.5,"variety":"Virginica"},{"petalArea":12.42,"sepalArea":21.08,"variety":"Virginica"},{"petalArea":9.18,"sepalArea":17.700000000000003,"variety":"Virginica"}]},"encoding":{"color":{"field":"variety","type":"nominal"},"x":{"field":"petalArea","type":"quantitative"},"y":{"field":"sepalArea","type":"quantitative"}},"height":400,"mark":{"tooltip":true,"type":"point"},"title":"Engineered features — petal area vs sepal area (colour = variety)","width":600});
>   }
>   var urls = {
>     'vega': 'https://cdn.jsdelivr.net/npm/vega@5',
>     'vega-lite': 'https://cdn.jsdelivr.net/npm/vega-lite@5',
>     'vega-embed': 'https://cdn.jsdelivr.net/npm/vega-embed@6'
>   };
>   if (typeof define === 'function' && define.amd) {
>     var paths = {};
>     for (var name in urls) { paths[name] = urls[name] + '?noext'; }
>     requirejs.config({ paths: paths });
>     require(['vega-embed'], draw);
>     return;
>   }
>   function load(url) {
>     return new Promise(function (resolve, reject) {
>       var script = document.createElement('script');
>       script.src = url;
>       script.onload = resolve;
>       script.onerror = reject;
>       document.head.appendChild(script);
>     });
>   }
>   window.dataframeVizVega = window.dataframeVizVega ||
>     load(urls['vega'])
>       .then(function () { return load(urls['vega-lite']); })
>       .then(function () { return load(urls['vega-embed']); })
>       .then(function () { return window.vegaEmbed; });
>   window.dataframeVizVega.then(draw);
> })();
> </script>

```haskell
html $ CT.toHtml $
    CT.chart ftdf
        |> CT.mark CT.Boxplot
        |> CT.enc CT.X     (DT.col @"variety")
        |> CT.enc CT.Y     (DT.col @"petalRatio")
        |> CT.enc CT.Color (DT.col @"variety")
        |> CT.title "Engineered feature — petal aspect ratio (length / width) by variety"
```

> <!-- scripths:mime text/html -->
> <div id="chart_f8a1fb8885ff625e"></div>
> <script>
> (function () {
>   function draw(vegaEmbed) {
>     vegaEmbed('#chart_f8a1fb8885ff625e', {"$schema":"https://vega.github.io/schema/vega-lite/v5.json","data":{"values":[{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":6.5,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":4.25,"variety":"Setosa"},{"petalRatio":4.666666666666667,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":15.0,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":8.0,"variety":"Setosa"},{"petalRatio":13.999999999999998,"variety":"Setosa"},{"petalRatio":11.0,"variety":"Setosa"},{"petalRatio":5.999999999999999,"variety":"Setosa"},{"petalRatio":3.75,"variety":"Setosa"},{"petalRatio":3.25,"variety":"Setosa"},{"petalRatio":4.666666666666667,"variety":"Setosa"},{"petalRatio":5.666666666666667,"variety":"Setosa"},{"petalRatio":5.0,"variety":"Setosa"},{"petalRatio":8.5,"variety":"Setosa"},{"petalRatio":3.75,"variety":"Setosa"},{"petalRatio":5.0,"variety":"Setosa"},{"petalRatio":3.4,"variety":"Setosa"},{"petalRatio":9.499999999999998,"variety":"Setosa"},{"petalRatio":8.0,"variety":"Setosa"},{"petalRatio":4.0,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":8.0,"variety":"Setosa"},{"petalRatio":8.0,"variety":"Setosa"},{"petalRatio":3.75,"variety":"Setosa"},{"petalRatio":15.0,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":5.999999999999999,"variety":"Setosa"},{"petalRatio":6.5,"variety":"Setosa"},{"petalRatio":13.999999999999998,"variety":"Setosa"},{"petalRatio":6.5,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":4.333333333333334,"variety":"Setosa"},{"petalRatio":4.333333333333334,"variety":"Setosa"},{"petalRatio":6.5,"variety":"Setosa"},{"petalRatio":2.666666666666667,"variety":"Setosa"},{"petalRatio":4.749999999999999,"variety":"Setosa"},{"petalRatio":4.666666666666667,"variety":"Setosa"},{"petalRatio":8.0,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":7.5,"variety":"Setosa"},{"petalRatio":6.999999999999999,"variety":"Setosa"},{"petalRatio":3.3571428571428577,"variety":"Versicolor"},{"petalRatio":3.0,"variety":"Versicolor"},{"petalRatio":3.266666666666667,"variety":"Versicolor"},{"petalRatio":3.0769230769230766,"variety":"Versicolor"},{"petalRatio":3.0666666666666664,"variety":"Versicolor"},{"petalRatio":3.4615384615384612,"variety":"Versicolor"},{"petalRatio":2.9375,"variety":"Versicolor"},{"petalRatio":3.3,"variety":"Versicolor"},{"petalRatio":3.538461538461538,"variety":"Versicolor"},{"petalRatio":2.785714285714286,"variety":"Versicolor"},{"petalRatio":3.5,"variety":"Versicolor"},{"petalRatio":2.8000000000000003,"variety":"Versicolor"},{"petalRatio":4.0,"variety":"Versicolor"},{"petalRatio":3.3571428571428577,"variety":"Versicolor"},{"petalRatio":2.769230769230769,"variety":"Versicolor"},{"petalRatio":3.1428571428571432,"variety":"Versicolor"},{"petalRatio":3.0,"variety":"Versicolor"},{"petalRatio":4.1,"variety":"Versicolor"},{"petalRatio":3.0,"variety":"Versicolor"},{"petalRatio":3.545454545454545,"variety":"Versicolor"},{"petalRatio":2.6666666666666665,"variety":"Versicolor"},{"petalRatio":3.0769230769230766,"variety":"Versicolor"},{"petalRatio":3.266666666666667,"variety":"Versicolor"},{"petalRatio":3.916666666666667,"variety":"Versicolor"},{"petalRatio":3.3076923076923075,"variety":"Versicolor"},{"petalRatio":3.1428571428571432,"variety":"Versicolor"},{"petalRatio":3.428571428571429,"variety":"Versicolor"},{"petalRatio":2.9411764705882355,"variety":"Versicolor"},{"petalRatio":3.0,"variety":"Versicolor"},{"petalRatio":3.5,"variety":"Versicolor"},{"petalRatio":3.454545454545454,"variety":"Versicolor"},{"petalRatio":3.7,"variety":"Versicolor"},{"petalRatio":3.25,"variety":"Versicolor"},{"petalRatio":3.1874999999999996,"variety":"Versicolor"},{"petalRatio":3.0,"variety":"Versicolor"},{"petalRatio":2.8125,"variety":"Versicolor"},{"petalRatio":3.1333333333333333,"variety":"Versicolor"},{"petalRatio":3.3846153846153846,"variety":"Versicolor"},{"petalRatio":3.1538461538461533,"variety":"Versicolor"},{"petalRatio":3.0769230769230766,"variety":"Versicolor"},{"petalRatio":3.666666666666667,"variety":"Versicolor"},{"petalRatio":3.2857142857142856,"variety":"Versicolor"},{"petalRatio":3.3333333333333335,"variety":"Versicolor"},{"petalRatio":3.3,"variety":"Versicolor"},{"petalRatio":3.230769230769231,"variety":"Versicolor"},{"petalRatio":3.5000000000000004,"variety":"Versicolor"},{"petalRatio":3.230769230769231,"variety":"Versicolor"},{"petalRatio":3.3076923076923075,"variety":"Versicolor"},{"petalRatio":2.727272727272727,"variety":"Versicolor"},{"petalRatio":3.1538461538461533,"variety":"Versicolor"},{"petalRatio":2.4,"variety":"Virginica"},{"petalRatio":2.6842105263157894,"variety":"Virginica"},{"petalRatio":2.8095238095238098,"variety":"Virginica"},{"petalRatio":3.1111111111111107,"variety":"Virginica"},{"petalRatio":2.6363636363636362,"variety":"Virginica"},{"petalRatio":3.1428571428571423,"variety":"Virginica"},{"petalRatio":2.6470588235294117,"variety":"Virginica"},{"petalRatio":3.5,"variety":"Virginica"},{"petalRatio":3.222222222222222,"variety":"Virginica"},{"petalRatio":2.44,"variety":"Virginica"},{"petalRatio":2.55,"variety":"Virginica"},{"petalRatio":2.7894736842105265,"variety":"Virginica"},{"petalRatio":2.619047619047619,"variety":"Virginica"},{"petalRatio":2.5,"variety":"Virginica"},{"petalRatio":2.125,"variety":"Virginica"},{"petalRatio":2.3043478260869565,"variety":"Virginica"},{"petalRatio":3.0555555555555554,"variety":"Virginica"},{"petalRatio":3.0454545454545454,"variety":"Virginica"},{"petalRatio":3.0000000000000004,"variety":"Virginica"},{"petalRatio":3.3333333333333335,"variety":"Virginica"},{"petalRatio":2.4782608695652177,"variety":"Virginica"},{"petalRatio":2.45,"variety":"Virginica"},{"petalRatio":3.35,"variety":"Virginica"},{"petalRatio":2.7222222222222223,"variety":"Virginica"},{"petalRatio":2.7142857142857144,"variety":"Virginica"},{"petalRatio":3.333333333333333,"variety":"Virginica"},{"petalRatio":2.6666666666666665,"variety":"Virginica"},{"petalRatio":2.7222222222222223,"variety":"Virginica"},{"petalRatio":2.6666666666666665,"variety":"Virginica"},{"petalRatio":3.6249999999999996,"variety":"Virginica"},{"petalRatio":3.2105263157894735,"variety":"Virginica"},{"petalRatio":3.2,"variety":"Virginica"},{"petalRatio":2.545454545454545,"variety":"Virginica"},{"petalRatio":3.4,"variety":"Virginica"},{"petalRatio":4.0,"variety":"Virginica"},{"petalRatio":2.6521739130434785,"variety":"Virginica"},{"petalRatio":2.3333333333333335,"variety":"Virginica"},{"petalRatio":3.0555555555555554,"variety":"Virginica"},{"petalRatio":2.6666666666666665,"variety":"Virginica"},{"petalRatio":2.5714285714285716,"variety":"Virginica"},{"petalRatio":2.3333333333333335,"variety":"Virginica"},{"petalRatio":2.217391304347826,"variety":"Virginica"},{"petalRatio":2.6842105263157894,"variety":"Virginica"},{"petalRatio":2.565217391304348,"variety":"Virginica"},{"petalRatio":2.2800000000000002,"variety":"Virginica"},{"petalRatio":2.2608695652173916,"variety":"Virginica"},{"petalRatio":2.6315789473684212,"variety":"Virginica"},{"petalRatio":2.6,"variety":"Virginica"},{"petalRatio":2.347826086956522,"variety":"Virginica"},{"petalRatio":2.833333333333333,"variety":"Virginica"}]},"encoding":{"color":{"field":"variety","type":"nominal"},"x":{"field":"variety","type":"nominal"},"y":{"field":"petalRatio","type":"quantitative"}},"height":400,"mark":{"tooltip":true,"type":"boxplot"},"title":"Engineered feature — petal aspect ratio (length / width) by variety","width":600});
>   }
>   var urls = {
>     'vega': 'https://cdn.jsdelivr.net/npm/vega@5',
>     'vega-lite': 'https://cdn.jsdelivr.net/npm/vega-lite@5',
>     'vega-embed': 'https://cdn.jsdelivr.net/npm/vega-embed@6'
>   };
>   if (typeof define === 'function' && define.amd) {
>     var paths = {};
>     for (var name in urls) { paths[name] = urls[name] + '?noext'; }
>     requirejs.config({ paths: paths });
>     require(['vega-embed'], draw);
>     return;
>   }
>   function load(url) {
>     return new Promise(function (resolve, reject) {
>       var script = document.createElement('script');
>       script.src = url;
>       script.onload = resolve;
>       script.onerror = reject;
>       document.head.appendChild(script);
>     });
>   }
>   window.dataframeVizVega = window.dataframeVizVega ||
>     load(urls['vega'])
>       .then(function () { return load(urls['vega-lite']); })
>       .then(function () { return load(urls['vega-embed']); })
>       .then(function () { return window.vegaEmbed; });
>   window.dataframeVizVega.then(draw);
> })();
> </script>

## Splitting into training and test sets

`randomSplit` is the equivalent of scikit-learn's `train_test_split`. We hold
out 30% of the data for testing and fix the random seed (42) so the split is
reproducible.

```haskell
import System.Random (mkStdGen)
import Data.Maybe
import Text.Read

n' <- fmap (fromMaybe (42 :: Int) . readMaybe) (mkWidget (textInput "seed" "42"))

let (trainDf, testDf) = D.randomSplit (mkStdGen n') 0.7 df

(D.dimensions trainDf, D.dimensions testDf)
```

> <!-- scripths:mime text/html -->
> <div id='sw_309_seed'></div><script>/*sabela:runtime:widgets*/sabelaTextInput({elId:"sw_309_seed",cid:309,name:"seed",value:"42"});</script>
> ((104,5),(46,5))

## Fitting the decision tree

`fitDecisionTree` takes a config, the target column (`variety`, a `Text`
column), and the training frame, and returns an `Expr Text` predicting the
species from the other columns.

```haskell
import qualified DataFrame.DecisionTree as DT

let model = DT.fit DT.defaultTreeConfig (D.text "variety") trainDf
```

The fitted model is a tree of `if`/`then`/`else` rules over the feature
columns, so we can print it and inspect the exact splits.

```haskell
putStrLn $ D.prettyPrint (DT.predict model)
```

> <!-- scripths:mime text/plain -->
> if petal.length .<=. 2.5999999999999996
>     "Setosa"
> else if petal.width .<=. 1.65
>     if petal.length .<=. 5.0
>         "Versicolor"
>     else
>         "Virginica"
> else
>     "Virginica"

## Making predictions

Because the model is an expression, we apply it to the test frame the same way
we'd add any derived column: with `D.derive`. Here we add a `predicted` column
next to the true `variety`.

```haskell
let scored = testDf |> D.derive "predicted" (D.predict model)

scored |> D.select ["variety", "predicted"]
       |> D.take 10
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="315#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","predicted"],"types":["Text","Text"],"rows":[["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"],["Setosa","Setosa"]],"total":10}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Measuring accuracy

We mark each test row as correct (`1.0`) or wrong (`0.0`) by comparing the true
and predicted labels with `F.eq`, then take the mean to get accuracy.

```haskell
import qualified DataFrame.Functions as F

let withCorrect =
        scored
            |> D.derive
                "is_correct"
                ( F.ifThenElse
                    (F.eq (F.text "variety") (F.text "predicted"))
                    (F.lit (1.0 :: Double))
                    (F.lit (0.0 :: Double))
                )

putStrLn ("Test accuracy: " ++ show (D.mean (F.double "is_correct") withCorrect))
```

> <!-- scripths:mime text/plain -->
> Test accuracy: 0.9130434782608695

## Confusion matrix

The original example built a confusion matrix by hand. With a `DataFrame` we get
it by grouping on the (actual, predicted) pair and counting. The diagonal
(`variety == predicted`) holds the correct predictions; off-diagonal entries are
the mistakes.

```haskell
scored |> D.groupBy ["variety", "predicted"]
       |> D.aggregate ["count" .= F.count (F.text "variety")]
       |> D.sortBy [D.Asc (D.text "variety"), D.Asc (D.text "predicted")]
```

> <!-- scripths:mime text/html -->
> <div class="sabela-grid" data-frame-slot="319#0" data-frame-query="_sabelaDataFrameQuery"><script type="application/json" class="sabela-grid-data">{"cols":["variety","predicted","count"],"types":["Text","Text","Int"],"rows":[["Setosa","Setosa","14"],["Versicolor","Versicolor","15"],["Versicolor","Virginica","3"],["Virginica","Versicolor","1"],["Virginica","Virginica","13"]],"total":5}</script></div><script>/*sabela:runtime:grid*/
> sabelaGridMountAll();</script>

## Conclusion

On a small, well-separated dataset like Iris, a decision tree gets high
accuracy and is easy to inspect.
