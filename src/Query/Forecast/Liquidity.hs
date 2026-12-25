-- | 残高の経路の分布と、資金不足の確率
module Query.Forecast.Liquidity
    ( Quantiles (..)
    , LiquidityRisk (..)
    , emptyLiquidity
    , quantilesOf
    , empiricalQuantile
    , liquidityRisk
    , wilson
    )
where

import Data.List (sort, unsnoc, (!?))
import Data.Maybe (fromMaybe)

import Domain.Shared.Money (Money (..), minor)
import Query.Forecast.Input


-- 予測 ----------------------------------------------------------------------

data Quantiles = Quantiles {
    qMedian :: Integer
    , qIntervals :: [(Rational, Integer, Integer)]
    }
    deriving stock (Eq, Show)


data LiquidityRisk = LiquidityRisk {
    lrShortfallProbability :: Double
    , lrShortfallSE :: Double
    , lrWilson :: (Double, Double)
    , lrFirstPassage :: [(Int, Double)]
    -- ^ ステップごとの初到達の累積確率
    , lrMinBalanceQuantiles :: Quantiles
    , lrCfar :: [(Rational, Integer)]
    , lrExpectedShortfall :: [(Rational, Double)]
    , lrRequiredLiquidity :: [(Rational, Integer)]
    }
    deriving stock (Eq, Show)


emptyLiquidity :: [Rational] -> LiquidityRisk
emptyLiquidity levels =
    LiquidityRisk {
        lrShortfallProbability = 0
        , lrShortfallSE = 0
        , lrWilson = (0, 0)
        , lrFirstPassage = []
        , lrMinBalanceQuantiles = Quantiles 0 [(level, 0, 0) | level <- levels]
        , lrCfar = [(level, 0) | level <- levels]
        , lrExpectedShortfall = [(level, 0) | level <- levels]
        , lrRequiredLiquidity = [(level, 0) | level <- levels]
        }


quantilesOf :: [Rational] -> [Integer] -> Quantiles
quantilesOf levels values =
    Quantiles {
        qMedian = empiricalQuantile 0.5 sorted
        , qIntervals =
            [ ( level
              , empiricalQuantile ((1 - fromRational level) / 2) sorted
              , empiricalQuantile ((1 + fromRational level) / 2) sorted
              )
            | level <- levels
            ]
        }
    where
        sorted = sort values


empiricalQuantile :: Double -> [Integer] -> Integer
empiricalQuantile _ [] = 0
empiricalQuantile p sorted =
    fromMaybe 0 (sorted !? index)
    where
        index =
            max
                0
                ( min
                    (length sorted - 1)
                    (ceiling (p * fromIntegral (length sorted)) - 1)
                )


liquidityRisk :: ForecastSpec -> [[Integer]] -> LiquidityRisk
liquidityRisk spec paths =
    LiquidityRisk {
        lrShortfallProbability = probability
        , lrShortfallSE = sqrt (probability * (1 - probability) / fromIntegral runs)
        , lrWilson = wilson probability runs
        , lrFirstPassage =
            [ ( step
              , fromIntegral (length [tau | Just tau <- firstPassages, tau <= step])
                    / fromIntegral runs
              )
            | step <- [1 .. fsHorizon spec]
            ]
        , lrMinBalanceQuantiles = quantilesOf levels minimums
        , lrCfar =
            [ (level, lowerQuantile level finalBalances - medianFinal)
            | level <- levels
            ]
        , lrExpectedShortfall =
            [ (level, expectedShortfall level)
            | level <- levels
            ]
        , lrRequiredLiquidity =
            [ ( level
              , max 0 (floorAmount - lowerQuantile level minimums)
              )
            | level <- levels
            ]
        }
    where
        runs = max 1 (length paths)
        floorAmount = minor (fsFloor spec)
        levels = fsLevels spec
        firstPassages =
            [ case [step | (step, balance) <- zip [1 ..] path, balance <= floorAmount] of
                step : _ -> Just step
                [] -> Nothing
            | path <- paths
            ]
        shortfalls = length [() | Just _ <- firstPassages]
        probability = fromIntegral shortfalls / fromIntegral runs
        minimums = map minimum paths
        finalBalances = [final | path <- paths, Just (_, final) <- [unsnoc path]]
        medianFinal = empiricalQuantile 0.5 (sort finalBalances)
        lowerQuantile level values =
            empiricalQuantile ((1 - fromRational level) / 2) (sort values)
        expectedShortfall level =
            let
                threshold = lowerQuantile level minimums
                tailValues = [m | m <- minimums, m <= threshold]
            in
                if null tailValues
                    then 0
                    else
                        fromIntegral (sum [floorAmount - m | m <- tailValues])
                            / fromIntegral (length tailValues)


-- | Wilson の区間（95%）。
wilson :: Double -> Int -> (Double, Double)
wilson p n =
    (max 0 (center - half), min 1 (center + half))
    where
        z = 1.96
        n' = fromIntegral n
        denominator = 1 + z * z / n'
        center = (p + z * z / (2 * n')) / denominator
        half =
            z
                * sqrt (p * (1 - p) / n' + z * z / (4 * n' * n'))
                / denominator
