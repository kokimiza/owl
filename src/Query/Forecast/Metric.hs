-- | 予測の良さの評価指標
module Query.Forecast.Metric
    ( mae
    , rmse
    , mase
    , brier
    , crpsSamples
    , pinball
    , coverage
    , calibration
    , adoptIfImproves
    )
where


-- 評価指標 ------------------------------------------------------------------

mae :: [Double] -> [Double] -> Double
mae actual predicted
    | null pairs = 0
    | otherwise = sum [abs (y - yhat) | (y, yhat) <- pairs] / fromIntegral (length pairs)
    where
        pairs = zip actual predicted


rmse :: [Double] -> [Double] -> Double
rmse actual predicted
    | null pairs = 0
    | otherwise =
        sqrt (sum [(y - yhat) ^ (2 :: Int) | (y, yhat) <- pairs] / fromIntegral (length pairs))
    where
        pairs = zip actual predicted


-- | 季節周期 @m@ の素朴な予測に対する改善度。
mase :: Int -> [Double] -> [Double] -> Double
mase season actual predicted
    | scale == 0 = 0
    | otherwise = mae actual predicted / scale
    where
        differences =
            [ abs (y - lagged)
            | (y, lagged) <- zip (drop season actual) actual
            ]
        scale
            | null differences = 0
            | otherwise = sum differences / fromIntegral (length differences)


brier :: [Double] -> [Bool] -> Double
brier probabilities outcomes
    | null pairs = 0
    | otherwise =
        sum [(p - outcome) ^ (2 :: Int) | (p, outcome) <- pairs]
            / fromIntegral (length pairs)
    where
        pairs = zip probabilities (map (\o -> if o then 1 else 0) outcomes)


-- | 標本による CRPS の推定。
crpsSamples :: [Double] -> Double -> Double
crpsSamples samples actual
    | null samples = 0
    | otherwise =
        meanAbsolute
            - pairMean / 2
    where
        n = fromIntegral (length samples)
        meanAbsolute = sum [abs (x - actual) | x <- samples] / n
        pairMean =
            sum [abs (x - y) | x <- samples, y <- samples] / (n * n)


pinball :: Double -> Double -> Double -> Double
pinball tau quantile actual =
    max (tau * (actual - quantile)) ((tau - 1) * (actual - quantile))


coverage :: [(Double, Double)] -> [Double] -> Double
coverage intervals actual
    | null pairs = 0
    | otherwise =
        fromIntegral (length [() | ((lo, hi), y) <- pairs, lo <= y && y <= hi])
            / fromIntegral (length pairs)
    where
        pairs = zip intervals actual


-- | 予測確率の区間ごとの実際の発生率（較正）。
calibration :: [Double] -> [Bool] -> [(Double, Double, Int)]
calibration probabilities outcomes =
    [ (lo, rate, count)
    | bucket <- [0 .. 9 :: Int]
    , let
        lo = fromIntegral bucket / 10
        inBucket =
            [ outcome
            | (p, outcome) <- zip probabilities outcomes
            , lo <= p && p < lo + 0.1 || (bucket == 9 && p == 1)
            ]
        count = length inBucket
        rate =
            if count == 0
                then 0
                else fromIntegral (length (filter id inBucket)) / fromIntegral count
    , count > 0
    ]


-- | 検証の誤差（小さいほど良い）が基準より改善したか。改善したモデルだけを採用する（DEC-035）。
adoptIfImproves :: Double -> Double -> Bool
adoptIfImproves baseline candidate = candidate < baseline
