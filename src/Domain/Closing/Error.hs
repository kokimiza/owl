{-# LANGUAGE OverloadedRecordDot #-}

-- | 締めの判断の失敗（設計書 6.11）。
module Domain.Closing.Error
    ( ClosingError (..)
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Closing.Entity
import Domain.Shared.Check

import Domain.Period.FiscalYear qualified as FY
import Domain.Reporting qualified as Report


data ClosingError
    = CloseBlocked [CheckResult]
    | Unacknowledged [CheckResult]
    | AlreadyClosed CloseId
    | PreviousPeriodOpen FY.PeriodId
    | YearHasOpenPeriods [FY.PeriodId]
    | LaterPeriodClosed CloseId
    | FiscalYearStillClosed CloseId
    | UnknownPeriod FY.PeriodId
    | UnknownFiscalYear FY.FiscalYearId
    | DuplicateCloseId CloseId
    | CloseNotFound CloseId
    | CloseAlreadyReopened CloseId
    | ClosingReportError Report.ReportError
    | NextFiscalYearError FY.PeriodError
    | InvalidCloseRange
    deriving stock (Data, Eq, Generic, Show)
