{-# LANGUAGE OverloadedRecordDot #-}

-- | 期間・年度の締めと再開（設計書 6.11）。
module Domain.Closing
    ( CloseId
    , CloseTarget (..)
    , CloseStatus (..)
    , Ack (..)
    , CloseReportIds (..)
    , PeriodClose
    , closeId
    , closeTarget
    , closeSequence
    , closeChecks
    , closeAcknowledgements
    , closePolicies
    , closeReports
    , closeStatus
    , closeCoverage
    , ClosingState
    , emptyClosings
    , findClose
    , allCloses
    , closedPeriods
    , closedThrough
    , ClosingContext (..)
    , ClosingCommand (..)
    , ClosingEvent (..)
    , ClosingEffect (..)
    , ClosingError (..)
    , decide
    , reopenClose
    , applyEvent
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Closing.ClosingService
import Domain.Closing.Entity
import Domain.Closing.Error
import Domain.Closing.ReopenService
import Domain.Closing.State
import Domain.Shared.Reason (Reason)

import Domain.Period.FiscalYear qualified as FY
import Domain.Reporting qualified as Report


data ClosingCommand
    = ClosePeriod CloseId FY.PeriodId CloseReportIds [Ack]
    | CloseYear CloseId FY.FiscalYearId CloseReportIds [Ack]
    | ReopenClose CloseId Reason
    deriving stock (Data, Eq, Generic, Show)


decide
    :: ClosingContext
    -> ClosingCommand
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
decide context command state reports = case command of
    ClosePeriod i period ids acks -> closeMonth context i period ids acks state reports
    CloseYear i year ids acks -> closeYear context i year ids acks state reports
    ReopenClose i reason -> reopenClose i reason state
