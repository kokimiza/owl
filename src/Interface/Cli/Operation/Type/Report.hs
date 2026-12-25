-- | 報告版の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Report (ReportOperation (..)) where

import Application.Port.Reporting.AmendReport (AmendReportRequest (..))
import Application.Port.Reporting.ApproveReport (ApproveReportRequest (..))
import Application.Port.Reporting.FinalizeReport (FinalizeReportRequest (..))
import Application.Port.Reporting.IssueReport (IssueReportRequest (..))


data ReportOperation
    = FinalizeReportOp FinalizeReportRequest
    | ApproveReportOp ApproveReportRequest
    | IssueReportOp IssueReportRequest
    | AmendReportOp AmendReportRequest
    deriving stock (Eq, Show)
