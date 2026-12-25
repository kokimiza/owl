-- | 一回の利息の根拠と、前の回から変わった理由
module Query.ScheduleView.Explanation
    ( PaymentChoice
    , PaymentExplanation (..)
    , InterestDifference (..)
    , explainPayment
    )
where

import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NE

import Domain.Contract
import Domain.Contract.Schedule
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))
import Query.ScheduleView.View


-- | 回の指し方：当初の番号か、期日。
type PaymentChoice = Either Int Day


-- | 一回の利息の根拠と、前の回から変わった理由。
data PaymentExplanation = PaymentExplanation {
    explainedLine :: PlannedLine
    , explainedPrevious :: Maybe PlannedLine
    -- ^ 比べた前の回（繰上返済の行とは比べない）
    , explainedDifferences :: [InterestDifference]
    , explainedRateChange :: Maybe AmendmentView
    -- ^ 利率を決めた変更。'Nothing' なら契約したときの条件
    , explainedTermsIn :: Maybe (Id 'KTx)
    -- ^ 契約したときの条件を記録した Tx
    }
    deriving stock (Eq, Show)


-- | 前の回と違う、利息の計算の材料（前の回の値と、この回の値）。
data InterestDifference
    = PrincipalDiffers [Money] [Money]
    | RateDiffers [Rational] [Rational]
    | -- | 月数と日数
      PeriodDiffers (Int, Integer) (Int, Integer)
    deriving stock (Eq, Show)


explainPayment :: ScheduleView -> PlannedLine -> PaymentExplanation
explainPayment view l =
    PaymentExplanation {
        explainedLine = l
        , explainedPrevious = previous
        , explainedDifferences = foldMap (`differences` l) previous
        , explainedRateChange =
            listToMaybe
                [ change
                | change <- reverse (viewAmendments view)
                , TermsAmended on (ChangeRate rate) <- [recordedAmendment (viewAmendment change)]
                , on <= dueOn l
                , rate `elem` map segmentRate (counted l)
                ]
        , explainedTermsIn = viewAgreedIn view
        }
    where
        planned = linesOf view
        previous
            | isInstallment (lineKey l) =
                listToMaybe
                    (reverse (filter (isInstallment . lineKey) (takeWhile ((/= lineKey l) . lineKey) planned)))
            | otherwise = Nothing
        counted = filter ((> 0) . yearFraction) . segments . calculation
        differences before after =
            [ PrincipalDiffers a b
            | let
                (a, b) = both segmentPrincipal
            , a /= b
            ]
                <> [ RateDiffers a b
                   | let
                        (a, b) = both segmentRate
                   , a /= b
                   ]
                <> [ PeriodDiffers a b
                   | let
                        (a, b) = (period before, period after)
                   , a /= b
                   ]
            where
                both :: Eq a => (InterestSegment -> a) -> ([a], [a])
                both of' = (distinct (map of' (counted before)), distinct (map of' (counted after)))
        distinct :: Eq a => [a] -> [a]
        distinct = map NE.head . NE.group
        period line =
            ( sum (map segmentMonths (counted line))
            , sum [segmentDays s + segmentLeapDays s | s <- counted line]
            )
