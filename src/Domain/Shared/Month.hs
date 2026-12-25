-- | 暦の月の初めと終わり。締め・期限・返済・配分が同じ計算を使う。
module Domain.Shared.Month
    ( monthStart
    , monthEnd
    , isMonthStart
    , isMonthEnd
    , monthIndex
    )
where

import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength, toGregorian)


monthStart :: Day -> Day
monthStart day = let (y, m, _) = toGregorian day in fromGregorian y m 1


monthEnd :: Day -> Day
monthEnd day = let (y, m, _) = toGregorian day in fromGregorian y m (gregorianMonthLength y m)


isMonthStart, isMonthEnd :: Day -> Bool
isMonthStart day = day == monthStart day
isMonthEnd day = day == monthEnd day


-- | 西暦の初めから数えた月の番号。月の隔たりは、番号の差で求める。
monthIndex :: Day -> Integer
monthIndex day = let (y, m, _) = toGregorian day in y * 12 + toInteger m
