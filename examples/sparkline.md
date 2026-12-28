# ASCII sparkline

A small reactive example: run all cells, then edit `seed`, `width`, or
`amplitude` to see the sparkline and summary stats update.

---

## 1) Parameters

```haskell
-- Change these, and everything below should update automatically.

seed :: Int
seed = 42

width :: Int
width = 64

amplitude :: Int
amplitude = 8

trend :: Int
trend = 1  -- try 0, 1, 2
```

## 2) Signal generator

Generate a deterministic pseudo-random series from `seed` with a linear trend.

```haskell
-- A tiny deterministic RNG (linear congruential generator)
next :: Int -> Int
next x = (1103515245 * x + 12345) `mod` 2147483647

stream :: Int -> [Int]
stream s = let s' = next s in s' : stream s'

-- Convert RNG output into a centered "wiggle" in [-amplitude..amplitude]
wiggle :: Int -> Int -> Int
wiggle amp x =
  let r = x `mod` (2 * amp + 1)
  in r - amp

-- Our final signal: wiggle + a gentle trend
signal :: Int -> Int -> Int -> [Int]
signal s n amp =
  take n $
    zipWith (+) (map (wiggle amp) (stream s))
               (map (\i -> (i * trend) `div` 8) [0..])
```

---

## 3) ASCII sparkline

Map each value onto a Unicode block character.

```haskell
blocks :: [Char]
blocks = "▁▂▃▄▅▆▇█"

clamp :: Int -> Int -> Int -> Int
clamp lo hi x = max lo (min hi x)

spark :: [Int] -> String
spark xs =
  let lo = minimum xs
      hi = maximum xs
      -- map x in [lo..hi] -> index in [0..7]
      toIdx x =
        if hi == lo then 0
        else (7 * (x - lo)) `div` (hi - lo)
  in map (\x -> blocks !! clamp 0 7 (toIdx x)) xs
```

---

## 4) Output

Render the sparkline alongside min, max, and mean. Editing any parameter above
re-runs this cell automatically.

```haskell
meanInt :: [Int] -> Int
meanInt xs = sum xs `div` max 1 (length xs)

rangeStr :: [Int] -> String
rangeStr xs = show (minimum xs) ++ " .. " ++ show (maximum xs)

bar :: Int -> Int -> String
bar w x =
  let k = clamp 0 w x
  in replicate k '█' ++ replicate (w - k) ' '

dashboard :: [Int] -> String
dashboard xs =
  let lo = minimum xs
      hi = maximum xs
      m  = meanInt xs
      -- show mean location as a bar
      pos =
        if hi == lo then 0
        else (32 * (m - lo)) `div` (hi - lo)
  in unlines
      [ "Sabela Spark Dashboard"
      , "──────────────────────"
      , spark xs
      , ""
      , "range : " ++ rangeStr xs
      , "mean  : " ++ show m
      , "mean@ : |" ++ bar 32 pos ++ "|"
      ]

let vals = signal seed width amplitude

putStrLn (dashboard vals)
```

---

Try changing one of the values in **Parameters**:

* `seed = 99`
* `width = 120`
* `amplitude = 2`
* `trend = 0`

Dependent cells re-run automatically.
