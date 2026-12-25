-- | 予定表から読み取る、残りの元本と、気づかずに済ませてはいけない結果（設計書 6.34）。
module Domain.Contract.Schedule.Outlook
    ( deriveBalanceOn
    , derivePrincipalDue
    , findLargerFinalPayment
    , findEarlierEnd
    )
where

import Control.Monad (guard)
import Data.Time.Calendar (Day)

import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Terms
import Domain.Shared.Money (Money (..))
import Domain.Shared.Month (withinYearOf)


-- | @day@ より前の回がすべて予定どおりだったときの、残りの元本。まだ実行していなければ 'Nothing'。
deriveBalanceOn :: Day -> FinancingTerms -> [PlannedLine] -> Maybe Money
deriveBalanceOn day terms planned
    | day < openingOn start = Nothing
    | otherwise =
        Just (foldl' (\_ l -> remaining l) (openingAmount start) (takeWhile ((< day) . dueOn) planned))
    where
        start = opening terms


-- | @day@ 以後に期日が来る元本を、1 年以内とそれより後に分ける。流動・非流動の区分の材料になる。
derivePrincipalDue :: Day -> FinancingTerms -> [PlannedLine] -> (Money, Money)
derivePrincipalDue day terms planned =
    (total (filter withinYear ahead), total (filter (not . withinYear) ahead))
    where
        ahead = filter ((>= day) . dueOn) planned
        withinYear = (<= withinYearOf day) . dueOn
        total = Money (currency (openingAmount (opening terms))) . sum . map (minor . principal)


{- | 最終回の支払額が、その前の回の 2 倍を超える（毎回の額が、利率や回数に対して足りない）：最終回とその前の回。

元本を最終回にまとめて返す条件では、約束どおりなので当てはまらない。
-}
findLargerFinalPayment
    :: FinancingTerms -> [Amendment] -> [PlannedLine] -> Maybe (PlannedLine, PlannedLine)
findLargerFinalPayment terms amendments planned = do
    guard
        ( Bullet
            `notElem` (repayment terms : [method | TermsAmended _ (ChangeRepayment method) <- amendments])
        )
    case reverse (installments planned) of
        final : before : _ | minor (paymentOf final) > 2 * minor (paymentOf before) -> Just (final, before)
        _ -> Nothing


{- | 約束した回数より前に返し終わる：予定の回数と約束した回数。

期間を短くする繰上返済をしたときと期日を変えたときは、回数が変わるのは選んだとおりなので当てはまらない。
-}
findEarlierEnd :: FinancingTerms -> [Amendment] -> [PlannedLine] -> Maybe (Int, Int)
findEarlierEnd terms amendments planned = do
    guard (not (any changesNumberOfDues amendments))
    guard (0 < number && number < agreed)
    Just (number, agreed)
    where
        number = length (installments planned)
        agreed = numberOfDues (dueDates terms)
        changesNumberOfDues = \case
            TermsAmended _ (ChangeDueDates _) -> True
            PrincipalPrepaid _ prepayment -> prepaymentEffect prepayment == KeepPayment
            _ -> False


installments :: [PlannedLine] -> [PlannedLine]
installments = filter (isInstallment . lineKey)
