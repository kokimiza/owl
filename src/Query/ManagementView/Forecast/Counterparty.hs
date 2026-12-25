{- | 取引先ごとの回収の速さ（設計書 6.24.7.3）。

階層ベイズの推定は検証していないので、参考として示すだけで、予測には使わない。
-}
module Query.ManagementView.Forecast.Counterparty
    ( CounterpartyForecast (..)
    , counterpartyForecast
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)

import Data.Map.Strict qualified as Map

import Domain.Master.Counterparty (CounterpartyId)
import Query.AdvancedForecast
    ( GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitHierarchicalHazard
    )
import Query.Forecast (SettlementObservation (..), SettlementSegment (..))
import Query.ManagementView.ForecastReport


data CounterpartyForecast = CounterpartyForecast {
    counterpartyEffects :: [CounterpartyEffect]
    , counterpartyWarnings :: [ForecastReportWarning]
    -- ^ モデルの検証に添える前提と警告
    , counterpartyDetail :: [(DetailKind, Double)]
    }
    deriving stock (Eq, Show)


-- | 取引先が 2 つ以上、決済が 10 件以上あるときだけ推定する。
counterpartyForecast :: (CounterpartyId -> Text) -> [SettlementObservation] -> CounterpartyForecast
counterpartyForecast nameOf observations =
    CounterpartyForecast {
        counterpartyEffects = foldMap effectsOf fitted
        , counterpartyWarnings =
            [HierarchicalReferenceOnlyWarning | isJust fitted]
                <> [InsufficientSettledWarning (length settled) | length settled < 10]
        , counterpartyDetail = foldMap detailOf fitted
        }
    where
        -- 回収の傾向なので、こちらが払う側の記録は混ぜない
        history = filter ((`elem` [FromCustomers, FromOthers]) . soSegment) observations
        settled = filter soSettled history
        weekly = concatMap weeklyObservations history
        fitted
            | length (nubOrd (mapMaybe soCounterparty settled)) >= 2
            , length settled >= 10
            , length weekly <= 20000 =
                fitHierarchicalHazard 20261220 2000 weekly
            | otherwise = Nothing
        effectsOf fit =
            [ effectOf (hhIntercept fit + effect) (nameOf i) (Map.findWithDefault [] i durations)
            | (i, effect) <- sortOn (nameOf . fst) (hhGroupEffects fit)
            ]
        durations = Map.fromListWith (<>) [(i, [soDuration o]) | o <- settled, Just i <- [soCounterparty o]]
        detailOf fit = [(SigmaDetail, hhSigma fit), (DrawsDetail, fromIntegral (hhDraws fit))]


-- | 週ごとの観測：決済した週だけが出来事になる。取引先のない明細は使わない。
weeklyObservations :: SettlementObservation -> [GroupObservation CounterpartyId]
weeklyObservations observation =
    [ GroupObservation i week (soSettled observation && week == weeks) []
    | Just i <- [soCounterparty observation]
    , week <- [1 .. weeks]
    ]
    where
        weeks = max 1 ((soDuration observation + 6) `div` 7)


-- | 取引先の効果を、平均の回収日数と、30 日を超えて遅れる確率に読み替える。
effectOf :: Double -> Text -> [Int] -> CounterpartyEffect
effectOf logHazard name durations =
    CounterpartyEffect {
        ceName = name
        , ceExpectedDays = 7 / weeklyHazard
        , ceDelayProbability = (1 - weeklyHazard) ** (30 / 7)
        , ceObservedDays =
            if null durations
                then Nothing
                else Just (fromIntegral (sum durations) / fromIntegral (length durations))
        , ceCount = length durations
        }
    where
        weeklyHazard = max 0.0001 (min 0.9999 (1 - exp (negate (exp logHazard))))
