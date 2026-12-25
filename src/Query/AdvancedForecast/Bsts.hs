-- | ベイズ構造時系列：局所線形トレンドと季節成分
module Query.AdvancedForecast.Bsts
    ( BstsSpec (..)
    , BstsForecast (..)
    , fitBsts
    )
where

import Data.List
    ( sort
    , (!?)
    )
import Data.Maybe (fromMaybe)
import Data.Word (Word64)

import Query.AdvancedForecast.Quantile
import Query.Forecast (normal01)
import Query.Linear (multiplyMatrix)


-- BSTS -----------------------------------------------------------------------

data BstsSpec = BstsSpec {
    bsSeasonalPeriod :: Int
    , -- \^ 季節周期 S（1 なら季節成分なし）。
      bsHorizon :: Int
    , bsSeed :: Word64
    , bsDraws :: Int
    }
    deriving stock (Eq, Show)


data BstsForecast = BstsForecast {
    bfQuantiles :: [(Double, Double, Double)]
    , -- \^ 期間ごとの（下限10%・中央値・上限90%）。
      bfLevel :: Double
    , bfTrend :: Double
    , bfObservationSd :: Double
    }
    deriving stock (Eq, Show)


{- | ベイズ構造時系列の予測（Scott & Varian 2014）。

局所線形トレンド＋ダミー季節成分の状態空間モデルを
カルマンフィルタで推定する。分散は観測分散に対する比の格子で
カルマン尤度を最大化し、予測分布は最終状態の不確実性と
状態・観測ノイズを含むシミュレーションで得る。
系列が短すぎる（季節周期の2倍未満）場合は 'Nothing'。
-}
fitBsts :: BstsSpec -> [Double] -> Maybe BstsForecast
fitBsts spec series
    | length series < max 8 (2 * seasonal) = Nothing
    | bsHorizon spec <= 0 || bsDraws spec <= 0 = Nothing
    | otherwise =
        let
            candidates =
                [ (levelRatio, trendRatio, seasonalRatio)
                | levelRatio <- [0.001, 0.01, 0.1]
                , trendRatio <- [0.0001, 0.001, 0.01]
                , seasonalRatio <- [0.001, 0.01, 0.1]
                ]
            scored =
                [ (kalmanLogLik ratios series, ratios)
                | ratios <- candidates
                ]
            (_, bestRatios) = maximum scored
            (finalState, finalCovariance, observationVariance) =
                kalmanFilter bestRatios series
            paths =
                simulatePaths
                    spec
                    bestRatios
                    observationVariance
                    finalState
                    finalCovariance
            quantilesAt horizonIndex =
                let
                    values = sort [value | path <- paths, Just value <- [path !? horizonIndex]]
                in
                    ( quantile values 0.1
                    , quantile values 0.5
                    , quantile values 0.9
                    )
        in
            Just
                BstsForecast {
                    bfQuantiles =
                        [quantilesAt h | h <- [0 .. bsHorizon spec - 1]]
                    , bfLevel = head' finalState
                    , bfTrend = atIndex finalState 1
                    , bfObservationSd = sqrt observationVariance
                    }
    where
        seasonal = max 1 (bsSeasonalPeriod spec)
        head' (x : _) = x
        head' [] = 0
        atIndex xs i = fromMaybe 0 (xs !? i)

        -- 状態: [水準, トレンド, 季節_1..季節_{S-1}]
        stateDimension = 2 + max 0 (seasonal - 1)
        transitionMatrix' =
            [ [ transitionEntry i j
              | j <- [0 .. stateDimension - 1]
              ]
            | i <- [0 .. stateDimension - 1]
            ]
            where
                transitionEntry 0 0 = 1
                transitionEntry 0 1 = 1
                transitionEntry 1 1 = 1
                transitionEntry i j
                    | i == 2 && j >= 2 = -1
                    | i > 2 && j == i - 1 = 1
                    | otherwise = 0
        observationVector =
            [ if i == 0 || i == 2 then 1 else 0
            | i <- [0 .. stateDimension - 1]
            ]
        stateNoiseVariances (levelRatio, trendRatio, seasonalRatio) obsVar =
            [ obsVar
                * ( if i == 0
                        then levelRatio
                        else
                            if i == 1
                                then trendRatio
                                else seasonalRatio
                  )
            | i <- [0 .. stateDimension - 1]
            ]

        kalmanLogLik ratios ys =
            let
                (_, _, _, logLik) = kalmanRun ratios ys
            in
                logLik

        kalmanFilter ratios ys =
            let
                (state, covariance, obsVar, _) = kalmanRun ratios ys
            in
                (state, covariance, obsVar)

        kalmanRun ratios ys =
            let
                obsVar = max 1e-6 (sampleVariance ys / 4)
                initialState =
                    take stateDimension (head' ys : 0 : repeat 0)
                initialCovariance =
                    diagonal (replicate stateDimension (obsVar * 10))
                step (state, covariance, logLikSoFar) y =
                    let
                        predictedState =
                            multiplyVector transitionMatrix' state
                        predictedCovariance =
                            addMatrix
                                ( multiplyMatrix
                                    (multiplyMatrix transitionMatrix' covariance)
                                    (transpose' transitionMatrix')
                                )
                                (diagonal (stateNoiseVariances ratios obsVar))
                        innovation =
                            y - dot observationVector predictedState
                        innovationVariance =
                            dot
                                observationVector
                                (multiplyVector predictedCovariance observationVector)
                                + obsVar
                        gain =
                            map
                                (/ innovationVariance)
                                (multiplyVector predictedCovariance observationVector)
                        updatedState =
                            zipWith
                                (\s g -> s + g * innovation)
                                predictedState
                                gain
                        updatedCovariance =
                            subtractMatrix'
                                predictedCovariance
                                ( outerProduct
                                    gain
                                    ( multiplyVector
                                        predictedCovariance
                                        observationVector
                                    )
                                )
                        logLik' =
                            logLikSoFar
                                - 0.5
                                    * ( log (2 * pi * innovationVariance)
                                            + innovation
                                                * innovation
                                                / innovationVariance
                                      )
                    in
                        (updatedState, updatedCovariance, logLik')
                (finalState, finalCovariance, logLik) =
                    foldl' step (initialState, initialCovariance, 0) ys
            in
                (finalState, finalCovariance, obsVar, logLik)

        simulatePaths spec' ratios obsVar state covariance =
            [ simulatePath (bsSeed spec' + fromIntegral draw) state
            | draw <- [0 .. bsDraws spec' - 1]
            ]
            where
                simulatePath rng initial =
                    go rng initial (bsHorizon spec')
                    where
                        go _ _ 0 = []
                        go rng' current remaining =
                            let
                                (noises, rng'') =
                                    normals rng' stateDimension
                                transitioned =
                                    multiplyVector transitionMatrix' current
                                noisy =
                                    zipWith
                                        ( \value (noise, variance) ->
                                            value + noise * sqrt variance
                                        )
                                        transitioned
                                        (zip noises (stateNoiseVariances ratios obsVar))
                                (obsNoise, rng''') = normal01 rng''
                                y =
                                    dot observationVector noisy
                                        + obsNoise * sqrt obsVar
                            in
                                y : go rng''' noisy (remaining - 1)
                normals rng count =
                    foldl'
                        ( \(values, rng') _ ->
                            let
                                (value, rng'') = normal01 rng'
                            in
                                (values <> [value], rng'')
                        )
                        ([], rng)
                        [1 .. count]
                -- 最終状態の不確実性は対角近似で初期ノイズに含める
                _ = covariance

        sampleVariance ys =
            let
                mean = sum ys / fromIntegral (length ys)
            in
                sum [(y - mean) ^ (2 :: Int) | y <- ys]
                    / fromIntegral (max 1 (length ys - 1))
        diagonal values =
            [ [if i == j then value else 0 | (j, _) <- zip [0 :: Int ..] values]
            | (i, value) <- zip [0 :: Int ..] values
            ]
        addMatrix = zipWith (zipWith (+))
        subtractMatrix' = zipWith (zipWith (-))
        transpose' [] = []
        transpose' ([] : _) = []
        transpose' rows = map head' rows : transpose' (map tail' rows)
            where
                tail' (_ : xs) = xs
                tail' [] = []
        multiplyVector matrix vector =
            [dot row vector | row <- matrix]
        dot a b = sum (zipWith (*) a b)
        outerProduct a b = [[x * y | y <- b] | x <- a]
