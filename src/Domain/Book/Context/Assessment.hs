-- | 誤謬の評価に渡す、対象の期間と報告の段階（設計書 6.17.4）。
module Domain.Book.Context.Assessment
    ( assessmentContext
    )
where

import Data.Foldable (find)
import Data.Maybe (isJust)

import Domain.Book.Context.Period
import Domain.Book.State
import Domain.Shared.DateRange (containsDay)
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
        periodFor
        (fmap Policy.versionRef . flip Policy.applicablePolicy (bookPolicies state))
    where
        periodFor ref = do
            date <- case ref of
                RefFact i ->
                    Fact.occurredOn . Fact.dates . Fact.revisionContent . Fact.currentRevision
                        <$> Fact.findFact i (bookFacts state)
                RefDecision i ->
                    Decision.inputEffectiveOn . Decision.decisionInput <$> Decision.findDecision i (bookDecisions state)
                RefJournal i -> Journal.accountingDate <$> Journal.findEntry i (bookLedger state)
                _ -> Nothing
            Period.InPeriod period _ <- pure (findBookPeriod state date)
            let
                closures = filter (containsDayAt date . Closing.closeCoverage) (Closing.allCloses (bookClosings state))
                current =
                    find
                        ( \c -> Closing.closeStatus c == Closing.Active && Closing.closeTarget c == Closing.MonthlyPeriod period
                        )
                        closures
                covers report = case Report.reportRange (Report.finalizedSpec report) of
                    Report.During range -> containsDay range date
                    Report.AsOfDay end -> samePeriod period end || any (elem (Report.finalizedId report) . Closing.closeReports) closures
            pure
                ( A.AffectedPeriod
                    period
                    (Closing.closeId <$> current)
                    [(Report.finalizedId r, stage r) | r <- Report.allReports (bookReports state), covers r]
                )
        containsDayAt = flip containsDay
        samePeriod period date = case findBookPeriod state date of
            Period.InPeriod p _ -> p == period
            Period.NoFiscalYear -> False
        stage r
            | not (null (Report.issuances r)) = A.Issued
            | isJust (Report.approvedOn r) = A.Approved
            | otherwise = A.Finalized
