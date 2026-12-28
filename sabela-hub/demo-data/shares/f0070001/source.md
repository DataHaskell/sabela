# Comparing top-5 league attackers by z-score

This notebook looks at goals + assists per 90 minutes for attackers across
Europe's top-5 leagues (2018-19 season) and computes how many standard
deviations each player sits above the mean.

## Loading the data

```haskell
-- cabal: build-depends: dataframe-mhs, granite, text

import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified DataFrame as D
import DataFrame ((.>=.), (|>))
import qualified DataFrame.Column as C
import qualified Granite.Svg as G

df <- D.readCsv "top5_attackers.csv"

getDbls nm frame = maybe [] id (lookup nm (D.columns frame) >>= C.columnToDoubles)

getStrs nm frame = maybe [] (map snd . C.columnToDisplayPairs) (lookup nm (D.columns frame))

computeZ minM =
  let q = df |> D.filter (D.double "minutes_90s" .>=. D.lit (fromIntegral minM))
      ga = getDbls "goals_assists_per90" q
      n = fromIntegral (length ga) :: Double
      mu = if n > 0 then sum ga / n else 0
      sd = if n > 1 then sqrt (sum [ (x - mu) ^ (2 :: Int) | x <- ga ] / (n - 1)) else 1
      wz = q |> D.derive "z" ((D.double "goals_assists_per90" - D.lit mu) / D.lit sd)
   in (q, ga, mu, sd, wz)

D.dimensions df
```

First 5 rows:

```haskell
md (D.toMarkdown' (df |> D.select ["player", "team", "minutes_90s", "goals_assists_per90"] |> D.take 5))
```

## Filtering by minutes played

Per-90 stats get noisy for players with only a handful of appearances. Use the
slider to set a minimum number of full 90-minute matches and recompute the
sample mean, standard deviation, and leaderboard.

```haskell
do
  minMatches <- mkWidget (slider "min_matches" (10 :: Int) 1 25)
  let (q, _, mu, sd, _) = computeZ minMatches
  let r3 x = fromIntegral (round (x * 1000) :: Int) / 1000 :: Double
  display $ md ("Qualified attackers (>= **" ++ show minMatches ++ "** full matches): **" ++ show (fst (D.dimensions q)) ++ "**  |  **Average G+A/90:** " ++ show (r3 mu) ++ "  |  **Std Dev:** " ++ show (r3 sd))
```

## Top 10 by z-score

```haskell
do
  minMatches <- widgetRead "min_matches" (10 :: Int)
  let (_, _, _, _, withZ) = computeZ minMatches
  let leaders = withZ |> D.sortBy [D.Desc (D.double "z")] |> D.take 10
  display $ md (D.toMarkdown' (leaders |> D.select ["player", "team", "goals_assists_per90", "z"]))
```

## Distribution

`Granite.Svg.gauss` plots the distribution in standard deviations and marks a
few well-known attackers along the curve.

```haskell
do
  minMatches <- widgetRead "min_matches" (10 :: Int)
  let (_, ga90, _, _, withZ) = computeZ minMatches
  let marquee = ["Messi", "Ronaldo", "Mbappé", "Neymar", "Lewandowski", "Salah"]
  let isMarquee p = any (`isInfixOf` p) marquee
  let sorted = withZ |> D.sortBy [D.Desc (D.double "z")]
  let markers = [ (T.pack nm, v) | (nm, v) <- zip (getStrs "player" sorted) (getDbls "goals_assists_per90" sorted), isMarquee nm ]
  display $ svg (T.unpack (G.gauss ga90 markers G.defPlot))
```
