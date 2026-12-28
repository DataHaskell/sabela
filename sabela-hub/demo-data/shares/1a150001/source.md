# Exploring the Iris dataset

A quick walkthrough of the Iris dataset using `dataframe-mhs` and Sabela's widgets.

## Loading the data

```haskell
-- cabal: build-depends: dataframe-mhs
import qualified DataFrame as D
import DataFrame ((.<=.), (.=), (|>))
import qualified DataFrame.Column as C
import qualified DataFrame.Functions as F

df <- D.readCsv "iris.csv"

getDbls nm = maybe [] id (lookup nm (D.columns df) >>= C.columnToDoubles)

getStrs nm = maybe [] (map snd . C.columnToDisplayPairs) (lookup nm (D.columns df))
```

```haskell
md (D.toMarkdown' (D.take 5 df))
```

## Scatter plot and lasso selection

Pick petal or sepal measurements from the dropdown, then drag a loop around a group of points to inspect those rows in the table below.

```haskell
do
  feature <- mkWidget (dropdown "feature" ["petal", "sepal"] "petal")
  let cap = if feature == "petal" then "Petal" else "Sepal"
  let lCol = feature ++ ".length"
  let wCol = feature ++ ".width"
  let pts = zip (getDbls lCol) (getDbls wCol)
  let colorBy = map (\v -> case v of { "Setosa" -> 0.0; "Versicolor" -> 1.0; _ -> 2.0 }) (getStrs "variety")
  let opts = defScatter { soAlpha = 0.85, soRadius = 5, soTitle = cap ++ " length vs. width", soXLabel = cap ++ " length (cm)", soYLabel = cap ++ " width (cm)", soColorBy = colorBy }
  _ <- mkWidget (scatterSelectWith "iris-petal-lasso" opts pts)
  pure ()
```

```haskell
do
  sel <- widgetRead "iris-petal-lasso" ([] :: [Int])
  let chosen = D.selectRows sel df
  let n = fst (D.dimensions chosen)
  display $ md ("**" ++ show n ++ "** of " ++ show (fst (D.dimensions df)) ++ " flowers selected" ++ (if n == 0 then " — draw a lasso on the plot above to begin." else ":"))
  if n == 0 then pure () else display $ md (D.toMarkdown' chosen)
```

## Averages by species

We can group by `variety` and compute the mean petal length and width for each species.

```haskell
let summary =
      df
        |> D.groupBy ["variety"]
        |> D.aggregate
          [ "avg_petal_length" .= F.mean (D.double "petal.length")
          , "avg_petal_width"  .= F.mean (D.double "petal.width")
          ]
in md (D.toMarkdown' summary)
```

## A simple threshold classifier

Setosa separates cleanly on petal length, while versicolor and virginica mostly split on petal width. Move the `petal_cut_x10` slider to see how accuracy changes across all 150 rows.

```haskell
do
  cutTenths <- mkWidget (slider "petal_cut_x10" 26 10 65)
  let cutVal = fromIntegral cutTenths / 10.0 :: Double
  let predExpr =
        D.ifThenElse (D.double "petal.length" .<=. D.lit cutVal) (D.lit "Setosa")
          (D.ifThenElse (D.double "petal.width" .<=. D.lit 1.65) (D.lit "Versicolor") (D.lit "Virginica"))
  let scored = df |> D.derive "predicted" predExpr
  let actuals = getStrs "variety"
  let preds = maybe [] (map snd . C.columnToDisplayPairs) (lookup "predicted" (D.columns scored))
  let correct = length [ () | (a, p) <- zip actuals preds, a == p ]
  let acc = fromIntegral correct / fromIntegral (max 1 (length actuals)) * 100 :: Double
  display $ md ("With `petal.length <= " ++ show cutVal ++ "`: **" ++ show correct ++ "/" ++ show (length actuals) ++ "** correct (**" ++ show (fromIntegral (round (acc * 10) :: Int) / 10 :: Double) ++ "%** accuracy)")
```
