-- | 利息の計算：期間を率・残高の変わり目で区切り、丸めは一度だけ行う。
module Domain.Contract.Schedule.Accrual
    ( StartOfAccrual (..)
    , PeriodEnd (..)
    , Progress (..)
    , roundInterest
    , accrualDate
    , accrue
    )
where

import Data.Time.Calendar (Day, addDays)

import Domain.Contract.Schedule.DueDate
import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Terms
import Domain.Shared.Money


-- | 次に数える利息の期間が、どこから始まるか。両端を数える約束で、最初の日を数えるかが変わる。
data StartOfAccrual = PeriodStart | WithinPeriod
    deriving stock Eq


-- | 数え終える日で利息の期間が終わるか、次の期日まで続くか。
data PeriodEnd = EndsPeriod | Continues
    deriving stock Eq


-- | ある時点までの計算の途中の値。
data Progress = Progress {
    balance :: Integer
    , accruedTo :: Day
    , startOfAccrual :: StartOfAccrual
    , carried :: [InterestSegment]
    -- ^ 次の期日に払う、期間の途中までの利息
    , knownRates :: [(Day, Rational)]
    , method' :: RepaymentMethod
    , convention :: InterestConvention
    , nextConvention :: InterestConvention
    -- ^ 次に始まる利息の期間から使う約束
    , months :: DueDateRule
    -- ^ 月割の区切りになる期日の規則
    , upcoming :: [Due]
    , nextNumber :: Int
    }


roundInterest :: Progress -> [InterestSegment] -> (Integer, RoundingResult)
roundInterest now parts =
    calculateRounding
        (rounding (convention now))
        (sum [toRational (minor (segmentPrincipal s)) * segmentRate s * yearFraction s | s <- parts])


-- | 利息をどの日まで数えるか。月割は日数を数えないので、期日が動いても変わらない。
accrualDate :: Progress -> Due -> Day
accrualDate now due = case dayCount (convention now) of
    Daily _ _ CountToMovedDate -> movedDate due
    Daily _ _ CountToOriginalDate -> originalDate due
    Monthly _ -> originalDate due


-- | 前に数え終えた日から指定の日までの利息を、利率が同じ区間に分ける。
accrue :: FinancingTerms -> PeriodEnd -> Day -> Progress -> [InterestSegment]
accrue terms ending end now = case dayCount (convention now) of
    Daily basis ends _ ->
        [ segment basis rate 0 (daysIn a b)
        | (a, b, rate) <- spans (addDays 1) (firstCounted ends) (lastCounted ends)
        ]
    Monthly basis ->
        [ segment basis rate whole broken
        | (a, b, rate) <- spans id start end
        , a < b
        , let
            (whole, broken) = wholeMonths (months now) a b
        ]
    where
        start = accruedTo now
        -- 期間を途中で分けた日は、初日を数える約束なら後ろの、数えない約束なら前の区間で一度だけ数える
        firstCounted ends = case ends of
            ExcludeLastDay -> start
            IncludeBothDays | startOfAccrual now == PeriodStart -> start
            _ -> addDays 1 start
        lastCounted ends = case ends of
            ExcludeLastDay -> addDays (-1) end
            ExcludeBothDays | ending == EndsPeriod -> addDays (-1) end
            _ -> end
        segment basis rate whole (ordinary, leap) =
            InterestSegment
                (Money (currency (openingAmount (opening terms))) (balance now))
                rate
                basis
                whole
                ordinary
                leap
        -- 区間を利率の適用開始日で切る。日数なら次の区間は翌日から、月割なら同じ日から始まる
        spans following a b =
            [ (from, to, rate)
            | ((since, rate), next) <-
                zip (knownRates now) (map (Just . fst) (drop 1 (knownRates now)) <> [Nothing])
            , let
                from = max a since
                to = maybe b (min b . lastBefore) next
            , from <= to
            ]
            where
                lastBefore day = if following day == day then day else addDays (-1) day
