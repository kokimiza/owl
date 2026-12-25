{-# LANGUAGE OverloadedRecordDot #-}

-- | 締めの記録（設計書 6.11）。
module Domain.Closing.Entity
    ( CloseId
    , CloseTarget (..)
    , CloseStatus (..)
    , Ack (..)
    , CloseReportIds (..)
    , PeriodClose (..)
    , closeId
    , closeTarget
    , closeCoverage
    , closeSequence
    , closeChecks
    , closeAcknowledgements
    , closePolicies
    , closeReports
    , closeStatus
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.Shared.Check
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)

import Domain.Period.FiscalYear qualified as FY
import Domain.Reporting qualified as Report


type CloseId = Id 'KClose


data CloseTarget = MonthlyPeriod FY.PeriodId | AnnualPeriod FY.FiscalYearId
    deriving stock (Data, Eq, Generic, Show)


data CloseStatus = Active | Reopened Reason deriving stock (Data, Eq, Generic, Show)


data Ack = Ack CheckId Reason deriving stock (Data, Eq, Generic, Show)


data CloseReportIds = CloseReportIds Report.ReportId Report.ReportId Report.ReportId
    deriving stock (Data, Eq, Generic, Show)


data PeriodClose = PeriodClose {
    closeKey :: CloseId
    , targetScope :: CloseTarget
    , coveredDates :: DateRange
    , sequenceNumber :: Integer
    , completedChecks :: [CheckResult]
    , recordedAcks :: [Ack]
    , governingPolicies :: [PolicyRef]
    , finalizedReports :: [Report.ReportId]
    , recordedStatus :: CloseStatus
    }
    deriving stock (Data, Eq, Generic, Show)


closeId :: PeriodClose -> CloseId
closeId = (.closeKey)


closeTarget :: PeriodClose -> CloseTarget
closeTarget = (.targetScope)


closeCoverage :: PeriodClose -> DateRange
closeCoverage = (.coveredDates)


closeSequence :: PeriodClose -> Integer
closeSequence = (.sequenceNumber)


closeChecks :: PeriodClose -> [CheckResult]
closeChecks = (.completedChecks)


closeAcknowledgements :: PeriodClose -> [Ack]
closeAcknowledgements = (.recordedAcks)


closePolicies :: PeriodClose -> [PolicyRef]
closePolicies = (.governingPolicies)


closeReports :: PeriodClose -> [Report.ReportId]
closeReports = (.finalizedReports)


closeStatus :: PeriodClose -> CloseStatus
closeStatus = (.recordedStatus)
