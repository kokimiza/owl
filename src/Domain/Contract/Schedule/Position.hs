-- | 任意の日までの未収・未払の利息。
module Domain.Contract.Schedule.Position
    ( InterestPosition (..)
    , PositionKind (..)
    , interestPosition
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day, addDays)
import GHC.Generics (Generic)

import Domain.Contract.Schedule.Accrual
import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Plan
import Domain.Contract.Schedule.Terms
import Domain.Shared.Money


-- | ある日の終わりに、期日の来ていない利息がどうなっているか。
data InterestPosition = InterestPosition {
    positionKind :: PositionKind
    , positionAmount :: Money
    , positionCalculation :: LineCalculation
    -- ^ その日までに発生した分の計算（先払いなら、払った利息のうち経過した分）
    }
    deriving stock (Data, Eq, Generic, Show)


data PositionKind
    = -- | 発生したが、まだ期日が来ていない（見越し）
      Accrued
    | -- | 払ったが、まだ期間が過ぎていない（繰延べ）。払った額
      Unexpired Money
    deriving stock (Data, Eq, Generic, Show)


{- | 指定した日の終わりの利息の見越し・繰延べ（設計書 6.34.4）。

その日が期日なら、その回は払うべきものとして数え終えている。元本の始まる前と、返し終えた後は 'Nothing'。
丸めは予定の回と同じ方式で一度だけ行う。
-}
interestPosition
    :: BusinessCalendar
    -> FinancingTerms
    -> [Amendment]
    -> Day
    -> Either [ScheduleError] (Maybe InterestPosition)
interestPosition calendar terms amendments day
    | day < openingOn (opening terms) = Right Nothing
    | otherwise = do
        (_, start) <- openingProgress calendar terms amendments
        now <- either (Left . pure) Right (advanceTo start)
        Right case upcoming now of
            due : _ | balance now > 0 -> Just (positionAt now due)
            _ -> Nothing
    where
        advanceTo timeline = case nextStep calendar terms timeline of
            Just (on, taken) | on <= day -> taken >>= advanceTo . snd
            _ -> Right (fst timeline)
        money = Money (currency (openingAmount (opening terms)))
        positionAt now due =
            let
                end = accrualDate now due
                -- 最後の日を数えない約束でも、指定した日そのものは過ぎているので数える
                through = case dayCount (convention now) of
                    Daily _ ExcludeLastDay _ -> addDays 1 day
                    _ -> day
                elapsedTo = max (accruedTo now) (min through end)
                -- 期間の終わりまで来ていれば、期間としての数え方をそのまま使う
                ending = if day >= end then EndsPeriod else Continues
                elapsed = carried now <> accrue terms ending elapsedTo now
                (earned, figure) = roundInterest now elapsed
                (paid, _) = roundInterest now (accrue terms EndsPeriod end now)
            in
                case timing (interest terms) of
                    InArrears -> InterestPosition Accrued (money earned) (LineCalculation elapsed figure)
                    InAdvance ->
                        InterestPosition (Unexpired (money paid)) (money (paid - earned)) (LineCalculation elapsed figure)
