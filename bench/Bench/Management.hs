-- | 管理会計と予測のベンチ。
module Bench.Management (managementBenchmarks) where

import Data.Time.Calendar (fromGregorian)
import Test.Tasty.Bench

import Data.Text qualified as T

import Domain.Shared.Money (Currency (JPY), Money (..))

import Query.AdvancedForecast qualified as Advanced
import Query.Forecast qualified as Forecast


managementBenchmarks :: [Benchmark]
managementBenchmarks =
    [ bgroup
        "management"
        [ bench
            "cash flow forecast (1000 runs, 20 items)"
            ( whnf
                ( length
                    . show
                    . Forecast.cashFlowForecast
                        Forecast.ForecastSpec {
                            Forecast.fsBaseTx = Nothing
                            , Forecast.fsOrigin = fromGregorian 2027 4 1
                            , Forecast.fsHorizon = 12
                            , Forecast.fsStep = Forecast.WeekStep
                            , Forecast.fsFloor = Money JPY 0
                            , Forecast.fsRuns = 1000
                            , Forecast.fsSeed = 42
                            , Forecast.fsModel = "settlement-dts/1"
                            , Forecast.fsLevels = [1 / 2, 4 / 5, 19 / 20]
                            }
                        (Money JPY 1000000)
                        Nothing
                        benchTraining
                        benchForecastItems
                )
                []
            )
        , bench
            "kaplan-meier (1000 observations)"
            (whnf (length . Forecast.kaplanMeier) benchTraining)
        , bench
            "bsts forecast (48 points, 500 draws)"
            ( whnf
                ( length
                    . show
                    . Advanced.fitBsts (Advanced.BstsSpec 12 12 42 500)
                )
                [100 + fromIntegral (t `mod` 12) | t <- [0 .. 47 :: Int]]
            )
        , bench
            "hierarchical hazard (400 observations, 500 iterations)"
            ( whnf
                (length . show . Advanced.fitHierarchicalHazard 42 500)
                [ Advanced.GroupObservation
                    (T.pack ("group" <> show (i `mod` 8)))
                    1
                    (even i)
                    []
                | i <- [1 .. 400 :: Int]
                ]
            )
        , bench
            "absorbing markov (12 bands)"
            ( whnf
                (length . show . uncurry Advanced.absorbingAnalysis)
                ( [ [if i == j then 0.5 else if j == i + 1 then 0.3 else 0 | j <- [0 .. 11 :: Int]]
                  | i <- [0 .. 11 :: Int]
                  ]
                , replicate 12 [0.15, 0.05]
                )
            )
        ]
    ]


benchTraining :: [Forecast.SettlementObservation]
benchTraining =
    [ Forecast.SettlementObservation
        "bench"
        Nothing
        Forecast.FromCustomers
        100000
        (10 + i `mod` 50)
        (i `mod` 5 /= 0)
        [fromIntegral (i `mod` 2)]
    | i <- [1 .. 1000 :: Int]
    ]


benchForecastItems :: [Forecast.ForecastItem]
benchForecastItems =
    [ Forecast.ForecastItem "bench" (100000 * fromIntegral i) 10 2 [0] Nothing Forecast.FromCustomers
    | i <- [1 .. 20 :: Int]
    ]
