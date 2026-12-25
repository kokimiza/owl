{-# LANGUAGE MultiWayIf #-}

-- | 報告の承認と交付の判断（設計書 6.12）。
module Domain.Reporting.IssueService
    ( approveReport
    , issueReport
    )
where

import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Domain.Reporting.Edition
import Domain.Reporting.Error
import Domain.Reporting.State
import Domain.Reporting.Statement
import Domain.Shared.DateRange (rangeEnd)


approveReport :: ReportId -> Day -> ReportState -> Either ReportError ReportEvent
approveReport i date reports = case findReport i reports of
    Nothing -> Left (ReportNotFound i)
    Just saved
        | replaced i reports -> Left (ReportAlreadyReplaced i)
        | Just _ <- approvedOn saved -> Left (ReportAlreadyApproved i)
        | date < endOf (reportRange (finalizedSpec saved)) -> Left ApprovalBeforePeriodEnd
        | otherwise -> Right (ReportApproved i date)
    where
        endOf (AsOfDay end) = end
        endOf (During range) = rangeEnd range


issueReport :: ReportId -> Issuance -> ReportState -> Either ReportError ReportEvent
issueReport i delivery reports = do
    saved <- maybe (Left (ReportNotFound i)) Right (findReport i reports)
    date <- maybe (Left (ReportNotApproved i)) Right (approvedOn saved)
    if
        | replaced i reports -> Left (ReportAlreadyReplaced i)
        | issuedOn delivery < date -> Left IssueBeforeApproval
        | T.null (T.strip (recipient delivery)) -> Left EmptyIssueRecipient
        | otherwise -> Right (ReportIssued i delivery)
