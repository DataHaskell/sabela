module LocalExample (
    movingAverage,
    normalize,
    summary,
) where

-- | Trailing moving average over a window of size @k@.
movingAverage :: Int -> [Double] -> [Double]
movingAverage k xs
    | k <= 0 = []
    | otherwise = go xs
  where
    go ys =
        let win = take k ys
         in if length win < k
                then []
                else (sum win / fromIntegral k) : go (drop 1 ys)

-- | Min-max normalize a list of values into @[0, 1]@.
normalize :: [Double] -> [Double]
normalize [] = []
normalize xs =
    let lo = minimum xs
        hi = maximum xs
        span' = hi - lo
     in if span' == 0
            then map (const 0) xs
            else map (\x -> (x - lo) / span') xs

-- | @(minimum, mean, maximum)@ of a non-empty list.
summary :: [Double] -> (Double, Double, Double)
summary [] = (0, 0, 0)
summary xs = (minimum xs, sum xs / fromIntegral (length xs), maximum xs)
