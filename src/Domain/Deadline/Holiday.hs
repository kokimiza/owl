-- | 休日と、休日に当たる期限の繰延べ。
module Domain.Deadline.Holiday
    ( japaneseHoliday
    , bankBusinessDay
    , bundledHolidays
    , deferDeadline
    )
where

import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Time.Calendar (Day, DayOfWeek (..), addDays, dayOfWeek, fromGregorian, toGregorian)

import Data.Set qualified as Set


{- | 国民の祝日・休日か。内閣府公表の一覧（2024〜2027年分）で判定し、
範囲外の年は 'Nothing'（分からないものは分からないと返す）。
-}
japaneseHoliday :: Day -> Maybe Bool
japaneseHoliday day = case toGregorian day of
    (year, _, _)
        | year `elem` [2024 .. 2027] -> Just (day `Set.member` bundledHolidays)
        | otherwise -> Nothing


{- | 銀行の営業日か。返済の期日を動かすかの判定に使う。
休日は日曜（銀行法第15条第1項）と、国民の祝日・12月31日から1月3日まで・土曜（銀行法施行令第5条第1項。
e-Gov 法令検索、2026-12-25確認）。祝日の一覧にない年の平日は 'Nothing'。
営業所ごとに告示・承認された休日（同条第2項）は含まない。
-}
bankBusinessDay :: Day -> Maybe Bool
bankBusinessDay day
    | dayOfWeek day `elem` [Saturday, Sunday] || aroundNewYear = Just False
    | otherwise = not <$> japaneseHoliday day
    where
        aroundNewYear = case toGregorian day of
            (_, 12, dom) -> dom == 31
            (_, 1, dom) -> dom <= 3
            _ -> False


-- | 内閣府「国民の祝日」一覧（syukujitsu.csv、2026-12-20確認）の2024〜2027年分。
bundledHolidays :: Set Day
bundledHolidays =
    Set.fromList
        [ fromGregorian year month dom
        | (year, days) <-
            [
                ( 2024
                ,
                    [ (1, 1)
                    , (1, 8)
                    , (2, 11)
                    , (2, 12)
                    , (2, 23)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 15)
                    , (8, 11)
                    , (8, 12)
                    , (9, 16)
                    , (9, 22)
                    , (9, 23)
                    , (10, 14)
                    , (11, 3)
                    , (11, 4)
                    , (11, 23)
                    ]
                )
            ,
                ( 2025
                ,
                    [ (1, 1)
                    , (1, 13)
                    , (2, 11)
                    , (2, 23)
                    , (2, 24)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 21)
                    , (8, 11)
                    , (9, 15)
                    , (9, 23)
                    , (10, 13)
                    , (11, 3)
                    , (11, 23)
                    , (11, 24)
                    ]
                )
            ,
                ( 2026
                ,
                    [ (1, 1)
                    , (1, 12)
                    , (2, 11)
                    , (2, 23)
                    , (3, 20)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (5, 6)
                    , (7, 20)
                    , (8, 11)
                    , (9, 21)
                    , (9, 22)
                    , (9, 23)
                    , (10, 12)
                    , (11, 3)
                    , (11, 23)
                    ]
                )
            ,
                ( 2027
                ,
                    [ (1, 1)
                    , (1, 11)
                    , (2, 11)
                    , (2, 23)
                    , (3, 21)
                    , (3, 22)
                    , (4, 29)
                    , (5, 3)
                    , (5, 4)
                    , (5, 5)
                    , (7, 19)
                    , (8, 11)
                    , (9, 20)
                    , (9, 23)
                    , (10, 11)
                    , (11, 3)
                    , (11, 23)
                    ]
                )
            ]
        , (month, dom) <- days
        ]


{- | 休日に当たる期限を翌日へ繰り延べる（国税通則法第10条第2項等）。
返り値の真偽は、祝日データの範囲外で繰り延べの要否を確定できないか。
-}
deferDeadline :: Day -> (Day, Bool)
deferDeadline = go False
    where
        go uncertain day
            | isDeferralDay day = go (uncertain || isNothing (japaneseHoliday day)) (addDays 1 day)
            | otherwise = (day, uncertain || isNothing (japaneseHoliday day))
        isDeferralDay day =
            dayOfWeek day `elem` [Saturday, Sunday]
                || japaneseHoliday day == Just True
                || case toGregorian day of
                    (_, 12, dom) -> dom >= 29
                    (_, 1, dom) -> dom <= 3
                    _ -> False
