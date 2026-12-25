-- | 発生日の決まり（設計書 6.24.3）。
module Domain.Management.Schedule
    ( Schedule (..)
    , DayOfMonth (..)
    , isValidSchedule
    , daysWithin
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength, toGregorian)
import GHC.Generics (Generic)


data DayOfMonth = MonthDay Int | EndOfMonth
    deriving stock (Data, Eq, Generic, Ord, Show)


data Schedule = Monthly DayOfMonth | Yearly Int DayOfMonth
    deriving stock (Data, Eq, Generic, Ord, Show)


isValidSchedule :: Schedule -> Bool
isValidSchedule = \case
    Monthly day -> isValidDay day
    Yearly month day -> 1 <= month && month <= 12 && isValidDay day
    where
        isValidDay = \case
            MonthDay n -> 1 <= n && n <= 31
            EndOfMonth -> True


-- | 期間内の発生日（両端を含む）。存在しない日はその月の末日に寄せる。
daysWithin :: Schedule -> Day -> Day -> [Day]
daysWithin schedule from to = filter (\day -> from <= day && day <= to) candidates
    where
        (fromYear, fromMonth, _) = toGregorian from
        (toYear, toMonth, _) = toGregorian to
        candidates = case schedule of
            Monthly day ->
                [ dayIn year month day
                | (year, month) <- takeWhile (<= (toYear, toMonth)) (iterate nextMonth (fromYear, fromMonth))
                ]
            Yearly month day -> [dayIn year month day | year <- [fromYear .. toYear]]
        nextMonth (year, month)
            | month == 12 = (year + 1, 1)
            | otherwise = (year, month + 1)


dayIn :: Integer -> Int -> DayOfMonth -> Day
dayIn year month = \case
    EndOfMonth -> fromGregorian year month monthLength
    MonthDay n -> fromGregorian year month (min n monthLength)
    where
        monthLength = gregorianMonthLength year month
