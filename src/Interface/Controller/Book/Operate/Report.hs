-- | 報告版の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Report (reportWrite) where

import Application.Command.Reporting.AmendReport (amendReport)
import Application.Command.Reporting.ApproveReport (approveReport)
import Application.Command.Reporting.FinalizeReport (finalizeReport)
import Application.Command.Reporting.IssueReport (issueReport)
import Application.Port.Reporting.AmendReport (AmendReportResponse (..))
import Application.Port.Reporting.ApproveReport (ApproveReportResponse (..))
import Application.Port.Reporting.FinalizeReport (FinalizeReportResponse (..))
import Application.Port.Reporting.IssueReport (IssueReportResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Report
import Interface.Controller.Book.Operate.Write


reportWrite :: ReportOperation -> Write
reportWrite = \case
    FinalizeReportOp r -> Write (with finalizeReport r) Finalized (pure . responseReport) none
    ApproveReportOp r -> Write (with approveReport r) Approved (\(ApproveReportResponse i) -> [i]) none
    IssueReportOp r -> Write (with issueReport r) Issued (\(IssueReportResponse i) -> [i]) none
    AmendReportOp r -> Write (with amendReport r) ReportAmended (pure . responseAmendedReport) none
