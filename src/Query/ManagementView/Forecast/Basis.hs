-- | 予測の根拠：どの明細の決済時期を何の記録から推定し、期日のない明細の期日を何からみなしたか（設計書 6.24.7.2）。
module Query.ManagementView.Forecast.Basis
    ( estimateRows
    , assumedDueRows
    )
where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Master.Counterparty (CounterpartyId)
import Query.Forecast
import Query.ManagementView.ForecastReport


-- | 取引先と向きごとの、推定に使った記録。額の大きい順。確率的な予測を出せなければ空。
estimateRows :: (CounterpartyId -> Text) -> SettlementModels -> [ForecastItem] -> [EstimateRow]
estimateRows nameOf models items =
    sortOn
        (Down . abs . esTotal)
        [ EstimateRow {
            esCounterparty = nameOf <$> counterparty
            , esSegment = segment
            , esScope = scope
            , esSettled = fittedEvents model
            , esUsesCovariates = usesCovariates model
            , esItems = count
            , esTotal = total
            }
        | ((counterparty, segment), (count, total, (scope, model))) <- Map.toList groups
        ]
    where
        groups =
            Map.fromListWith
                (\(n, a, estimate) (m, b, _) -> (n + m, a + b, estimate))
                [ ((fiCounterparty i, fiSegment i), (1, fiAmount i, estimate))
                | i <- items
                , Just estimate <- [estimateFor models i]
                ]


-- | 期日の記録がない明細の、みなした根拠ごとの件数と合計。
assumedDueRows :: [ForecastItem] -> [(DueBasis, Int, Integer)]
assumedDueRows items =
    [ (basis, count, total)
    | (basis, (count, total)) <-
        Map.toList (Map.fromListWith add [(fiDueBasis i, (1, fiAmount i)) | i <- items])
    , basis /= DueRecorded
    ]
    where
        add (n, a) (m, b) = (n + m, a + b)
