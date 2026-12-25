-- | 月ごとの現金の増減の予測と、その検証（設計書 6.24.7.5）。
module Query.ManagementView.Forecast.Monthly
    ( MonthlyForecast (..)
    , monthlyForecast
    )
where

import Control.Monad (guard)
import Data.List (unsnoc)
import Data.Maybe (isNothing, listToMaybe)
import Data.Time.Calendar (Day, addDays)

import Domain.Management.Tags (PeriodKey, periodKeyEnd, periodKeyStart, shiftPeriodKey)
import Query.AdvancedForecast (BstsForecast (..), BstsSpec (..), fitBsts)
import Query.Forecast (adoptIfImproves)
import Query.ManagementView.Forecast.Input (CashMovement (..), monthlyCashBefore)
import Query.ManagementView.ForecastReport


data MonthlyForecast = MonthlyForecast {
    monthlyBands :: [(PeriodKey, Double, Double, Double)]
    , monthlyActual :: [(PeriodKey, Double)]
    -- ^ 直近 12 か月の実績
    , monthlyReport :: ModelReport
    }
    deriving stock (Eq, Show)


-- | 隙間のない月次の系列から作る。8 か月に満たなければ予測しない。検証には、その日までに記録した動き（@recorded@）で学習する。
monthlyForecast :: (Day -> Maybe [CashMovement]) -> [(PeriodKey, Integer)] -> MonthlyForecast
monthlyForecast recorded months =
    MonthlyForecast {
        monthlyBands =
            [ (shiftPeriodKey offset final, lower, median, upper)
            | Just fit <- [fitted]
            , Just final <- [lastMonth]
            , (offset, (lower, median, upper)) <- zip [1 ..] (bfQuantiles fit)
            ]
        , monthlyActual = drop (length months - 12) [(month, fromIntegral amount) | (month, amount) <- months]
        , monthlyReport =
            ModelReport {
                mrKind = BstsModel
                , mrTrainingFrom = periodKeyStart . fst <$> listToMaybe months
                , mrTrainingTo = periodKeyEnd <$> lastMonth
                , mrTrainingCount = length series
                , mrBacktestMae = fst <$> held
                , mrBaselineMae = snd <$> held
                , mrCoverage = Nothing
                , mrAdoptable = (\(mae, naive) -> adoptIfImproves naive mae) <$> held
                , mrWarnings = [BstsInsufficientWarning (length series) | isNothing fitted]
                }
        }
    where
        series = map (fromIntegral . snd) months
        lastMonth = fst . snd <$> unsnoc months
        spec = BstsSpec (if length series >= 24 then 12 else 1) horizonMonths 20261220 500
        fitted = if length series >= 8 then fitBsts spec series else Nothing
        held = if length series >= 8 + horizonMonths then holdout recorded spec months else Nothing


horizonMonths :: Int
horizonMonths = 3


{- | 最後の 3 か月の前に立ち、その日までに記録した月だけで学習したときの誤差（モデル・直前の月を続ける基準）。
後から記録した月があり、直前の月までがそろわなければ、検証しない。
-}
holdout
    :: (Day -> Maybe [CashMovement]) -> BstsSpec -> [(PeriodKey, Integer)] -> Maybe (Double, Double)
holdout recorded spec months = do
    let
        (before, after) = splitAt (length months - horizonMonths) months
        errorOf predictions =
            sum (zipWith (\a (_, b) -> abs (a - fromIntegral b)) predictions after) / fromIntegral horizonMonths
    (_, (lastMonth, _)) <- unsnoc before
    let
        cutoff = periodKeyEnd lastMonth
    known <- monthlyCashBefore (addDays 1 cutoff) . filter ((<= cutoff) . movedOn) <$> recorded cutoff
    guard (length known >= 8)
    (_, (_, naive)) <- unsnoc known
    fit <- fitBsts spec (map (fromIntegral . snd) known)
    pure
        ( errorOf [median | (_, median, _) <- bfQuantiles fit]
        , errorOf (replicate horizonMonths (fromIntegral naive))
        )
