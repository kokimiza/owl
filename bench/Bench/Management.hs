-- | 管理会計と予測のベンチ。
module Bench.Management (managementBenchmarks) where

import Data.Time.Calendar (fromGregorian)
import Test.Tasty.Bench

import Data.Text qualified as T

import Bench.Material (Material (..))
import Domain.Book (BookState, bookEvidence, bookManagement)
import Domain.Book.Context.Agreement (managementContext)
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Occasion (Occasion (..))
import Query.RecurringView (recurringView)
import Support.Fixtures (mkId)
import Support.History (historyState)

import Domain.Management qualified as Management
import Query.AdvancedForecast qualified as Advanced
import Query.Forecast qualified as Forecast


managementBenchmarks :: Material -> [Benchmark]
managementBenchmarks Material {rich, many} =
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
            "settlement model (5000 observations, 7 covariates)"
            (whnf (length . show . Forecast.fitDiscreteSurvival) manyObservations)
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
        , bench
            "recurring occurrences (100 recurring transactions, 10 years)"
            ( whnf
                ( length
                    . show
                    . \state ->
                        recurringView
                            (fromGregorian 2027 12 31)
                            (managementContext Recording (historyState many))
                            state
                            (bookEvidence (historyState many))
                )
                (hundredRecurring (historyState rich))
            )
        ]
    ]


-- | 履歴の定期取引を写した 100 件（2019 年 1 月からの毎月）。
hundredRecurring :: BookState -> Management.ManagementState
hundredRecurring state =
    foldl'
        Management.applyEvent
        (bookManagement state)
        [ Management.RecurringRegistered
            (mkId (30000 + i))
            (Management.recurringContent source) {
                Management.riStartsOn = fromGregorian 2019 1 1
                , Management.riEndsOn = Nothing
                }
        | source <- take 1 (Management.findAllRecurring (bookManagement state))
        , i <- [1 .. 100]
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


-- | 説明変数の組合せが多い決済の履歴。
manyObservations :: [Forecast.SettlementObservation]
manyObservations =
    [ Forecast.SettlementObservation
        "bench"
        Nothing
        Forecast.FromCustomers
        100000
        (10 + i `mod` 50)
        (i `mod` 5 /= 0)
        [ fromIntegral (i `mod` 7) / 2 - 1
        , fromIntegral (i `mod` 3)
        , if i `mod` 4 == 1 then 1 else 0
        , if i `mod` 4 == 2 then 1 else 0
        , if i `mod` 4 == 3 then 1 else 0
        , fromIntegral (i `mod` 11 `div` 3) / 5
        , fromIntegral (i `mod` 13 `div` 9)
        ]
    | i <- [1 .. 5000 :: Int]
    ]


benchForecastItems :: [Forecast.ForecastItem]
benchForecastItems =
    [ Forecast.ForecastItem
        "bench"
        (100000 * fromIntegral i)
        0
        10
        2
        Forecast.DueRecorded
        [0]
        Nothing
        Forecast.FromCustomers
    | i <- [1 .. 20 :: Int]
    ]
