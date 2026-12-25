-- | 期日の導出（月末・存在しない日・休日の扱い）。
module Domain.Contract.Schedule.DueDate
    ( Due (..)
    , daysIn
    , wholeMonths
    , monthly
    , monthEnd
    , duesFrom
    , moveDueDate
    , validateDueDates
    )
where

import Data.Time.Calendar
    ( Day
    , addDays
    , addGregorianMonthsClip
    , diffDays
    , fromGregorian
    , gregorianMonthLength
    , isLeapYear
    , toGregorian
    )

import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Terms
import Domain.Shared.Validation (Validation, check)


-- | 期日の列の一つ。
data Due = Due {
    dueNumber :: Int
    , originalDate :: Day
    , movedDate :: Day
    , uncertain :: Bool
    }


-- | 両端を含む日数を、平年とうるう年に分ける。
daysIn :: Day -> Day -> (Integer, Integer)
daysIn a b = (sum [n | (False, n) <- years], sum [n | (True, n) <- years])
    where
        yearOf day = let (y, _, _) = toGregorian day in y
        years =
            [ (isLeapYear y, 1 + diffDays (min b (fromGregorian y 12 31)) (max a (fromGregorian y 1 1)))
            | y <- [yearOf a .. yearOf b]
            ]


-- | 期日と同じ日で区切った月の数と、残りの日数。
wholeMonths :: DueDateRule -> Day -> Day -> (Int, (Integer, Integer))
wholeMonths rule a b = case (filter (>= a) near, filter (<= b) (reverse far)) of
    (first : _, final : _) | first <= final -> (monthsApart first final, daysBetween a first `both` daysBetween final b)
    _ -> (0, daysBetween a b)
    where
        near = [monthly rule (monthsApart (firstDueOn rule) a + k) | k <- [-1, 0, 1]]
        far = [monthly rule (monthsApart (firstDueOn rule) b + k) | k <- [-1, 0, 1]]
        daysBetween from to = if from < to then daysIn from (addDays (-1) to) else (0, 0)
        both (x, y) (z, w) = (x + z, y + w)
        monthsApart from to =
            let
                (y1, m1, _) = toGregorian from
                (y2, m2, _) = toGregorian to
            in
                fromInteger (y2 - y1) * 12 + m2 - m1


-- | 最初の期日から数えた月の期日。
monthly :: DueDateRule -> Int -> Day
monthly rule n = case dueDay rule of
    SameDayOfMonth -> shifted
    EndOfMonth -> monthEnd shifted
    where
        shifted = addGregorianMonthsClip (toInteger n) (firstDueOn rule)


monthEnd :: Day -> Day
monthEnd day = let (y, m, _) = toGregorian day in fromGregorian y m (gregorianMonthLength y m)


duesFrom :: BusinessCalendar -> Int -> DueDateRule -> [Due]
duesFrom calendar number rule =
    [ Due (number + n) original moved unsure
    | n <- [0 .. numberOfDues rule - 1]
    , let
        original = monthly rule (n * cycleInMonths rule)
        (moved, unsure) = moveDueDate calendar (holidayRule rule) original
    ]


-- | 休日の扱いに従って期日を動かす。休日か分からない日は動かさず、確かでないと示す。
moveDueDate :: BusinessCalendar -> HolidayRule -> Day -> (Day, Bool)
moveDueDate calendar rule original = case rule of
    KeepDueDate -> (original, False)
    PreviousBusinessDay -> toward (-1) original
    NextBusinessDay -> toward 1 original
    NextBusinessDayInMonth
        | fst next <= monthEnd original -> next
        | otherwise -> toward (-1) original
    where
        next = toward 1 original
        toward step day = case calendar day of
            Just True -> (day, False)
            Just False -> toward step (addDays step day)
            Nothing -> (day, True)


validateDueDates :: DueDateRule -> Validation [ScheduleError] ()
validateDueDates rule =
    check (cycleInMonths rule >= 1) (InvalidCycle (cycleInMonths rule))
        *> check
            (numberOfDues rule >= 1 && numberOfDues rule <= mostDues)
            (InvalidNumberOfDues (numberOfDues rule))
        *> check
            (dueDay rule == SameDayOfMonth || monthEnd (firstDueOn rule) == firstDueOn rule)
            (FirstDueNotAtMonthEnd (firstDueOn rule))
    where
        -- 毎月払いで 100 年。打ち間違いで終わらない計算を始めないための上限
        mostDues = 1200
