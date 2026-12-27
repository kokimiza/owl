-- | 届いた報告の確定・承認・交付の記録の、やり直し（eyrie の設計書 8.4「確定した報告」）。
module Domain.Book.Step.Report (redecideReport) where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)

import Domain.Book (BookCommand (..), BookError (..), decideReceived)
import Domain.Book.Reporting (amendReportOn, finalizeReportOn)
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Event

import Domain.Assessment qualified as Assessment
import Domain.Decision qualified as Decision
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report


{- | @knew@ は、その範囲を書いた人を知っていたか。

確定した報告は、書いた人が知っていた記帳・方針・判断だけから計算し直す。並行した記録は、報告に入っていなくても断らない。

基準の記録（'Report.reportAt'）が、書いた人の見ていた末端かは、記録の名前がないので確かめていない。
-}
redecideReport
    :: (Cell -> Bool) -> Report.ReportEvent -> BookState -> Either [BookError] [DomainEvent]
redecideReport knew event state = case event of
    Report.ReportApproved i date -> decideReceived (ApproveReport i date) state
    Report.ReportIssued i delivery -> decideReceived (IssueReport i delivery) state
    Report.ReportFinalized report
        | isJust (Report.amendedTarget (Report.reportLineage edition)) ->
            finalized (amendReportOn decisions assessments i edition state)
        | otherwise ->
            let
                again policies =
                    finalized
                        (finalizeReportOn ledger policies (Report.reportAt specification) i specification edition state)
                results@(now :| _) = again <$> policiesSeen
            in
                -- どの版までを知っていたかは分からないので、記録と同じ版を示すものを選ぶ
                fromMaybe now (find (either (const False) (any (hasSamePolicies report))) results)
        where
            i = Report.finalizedId report
            specification = Report.finalizedSpec report
            edition = Report.finalizedEdition report
    where
        ledger = Journal.withoutPostings (not . knew . PostingCell) (bookLedger state)
        policiesSeen
            | knew PolicyCell = bookPolicies state :| []
            | otherwise = Policy.policyHistory (bookPolicies state)
        decisions = Decision.withoutSupersessions (not . knew . DecisionCell) (bookDecisions state)
        assessments = Assessment.withoutSupersessions (not . knew . AssessmentCell) (bookAssessments state)
        finalized = fmap \case
            Report.NewReport new -> [ReportEvent new]
            Report.ExistingReport _ -> []
        hasSamePolicies report = \case
            ReportEvent (Report.ReportFinalized new) -> policiesOf new == policiesOf report
            _ -> False
        policiesOf = Report.statementPolicies . Report.finalizedStatement
