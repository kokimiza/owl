-- | 誤謬の評価に渡す、対象の期間と報告の段階（設計書 6.17.4）。
module Domain.Book.Context.Assessment
    ( assessmentContext
    , Milestone (..)
    , affectedPeriods
    )
where

import Data.Data (Data)
import Data.Foldable (find, toList)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import GHC.Generics (Generic)

import Domain.Book.Context.Period
import Domain.Book.State
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Ref (EntityRef (..))

import Domain.Assessment qualified as A
import Domain.Closing qualified as Closing
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report


assessmentContext :: BookState -> A.AssessmentContext
assessmentContext state =
    A.AssessmentContext
        (listToMaybe . affectedPeriods (const True) state)
        (fmap Policy.versionRef . flip Policy.applicablePolicy (bookPolicies state))


-- | 締めと報告の、後から変わる段階。評価は、書いた人が知っていた段階を写し取る。
data Milestone
    = Closed (Id 'KClose)
    | Reopened (Id 'KClose)
    | ReportFinalized (Id 'KReport)
    | ReportApproved (Id 'KReport)
    | ReportIssued (Id 'KReport)
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 対象の期間と、知っている締めと報告の段階。事実は、今の内容の日付のものを先頭に、訂正の前の日付のものも返す。
@knew@ は、その段階を知っていたか。
-}
affectedPeriods :: (Milestone -> Bool) -> BookState -> EntityRef -> [A.AffectedPeriod]
affectedPeriods knew state = mapMaybe onDate . datesOf
    where
        datesOf = \case
            RefFact i ->
                foldMap
                    (map (Fact.occurredOn . Fact.dates . Fact.revisionContent) . toList . Fact.factRevisions)
                    (Fact.findFact i (bookFacts state))
            RefDecision i ->
                Decision.inputEffectiveOn . Decision.decisionInput
                    <$> toList (Decision.findDecision i (bookDecisions state))
            RefJournal i -> Journal.accountingDate <$> toList (Journal.findEntry i (bookLedger state))
            _ -> []
        closes = filter (knew . Closed . Closing.closeId) (Closing.allCloses (bookClosings state))
        reports = filter (knew . ReportFinalized . Report.finalizedId) (Report.allReports (bookReports state))
        isActive c = Closing.closeStatus c == Closing.Active || not (knew (Reopened (Closing.closeId c)))
        onDate date = do
            Period.InPeriod period _ <- pure (findBookPeriod state date)
            let
                closures = filter (containsDayAt date . Closing.closeCoverage) closes
                current =
                    find
                        (\c -> isActive c && Closing.closeTarget c == Closing.MonthlyPeriod period)
                        closures
                covers report = case Report.reportRange (Report.finalizedSpec report) of
                    Report.During range -> containsDay range date
                    Report.AsOfDay end -> samePeriod period end || any (elem (Report.finalizedId report) . Closing.closeReports) closures
            pure
                ( A.AffectedPeriod
                    period
                    (Closing.closeId <$> current)
                    [(Report.finalizedId r, stage r) | r <- reports, covers r]
                )
        containsDayAt = flip containsDay
        samePeriod period date = case findBookPeriod state date of
            Period.InPeriod p _ -> p == period
            Period.NoFiscalYear -> False
        stage r
            | knew (ReportIssued (Report.finalizedId r)) && not (null (Report.issuances r)) = A.Issued
            | knew (ReportApproved (Report.finalizedId r)) && isJust (Report.approvedOn r) = A.Approved
            | otherwise = A.Finalized
