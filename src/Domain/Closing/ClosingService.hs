{-# LANGUAGE OverloadedRecordDot #-}

-- | 月次と年次の締めの判断。確認事項・順序・報告の確定を一つにまとめる（設計書 6.11）。
module Domain.Closing.ClosingService
    ( ClosingContext (..)
    , ClosingEffect (..)
    , closeMonth
    , closeYear
    , addSuccessor
    , closingRange
    , createClose
    , prepareReports
    )
where

import Control.Monad (foldM)
import Data.Bifunctor (bimap)
import Data.Data (Data)
import Data.Foldable (find, toList)
import Data.Time.Calendar (Day, addDays, addGregorianMonthsClip)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Closing.Entity
import Domain.Closing.Error
import Domain.Closing.State
import Domain.Shared.Check
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd)
import Domain.Shared.Id

import Domain.Period.FiscalYear qualified as FY
import Domain.Reporting qualified as Report


data ClosingContext = ClosingContext {
    closingYears :: FY.FiscalYearState
    , reportContext :: Report.ReportContext
    , readinessFor :: DateRange -> [CheckResult]
    , policiesFor :: DateRange -> [PolicyRef]
    }


data ClosingEffect
    = ClosingChanged ClosingEvent
    | ClosingReport Report.ReportEvent
    | ClosingPeriod FY.PeriodEvent
    deriving stock (Data, Eq, Generic, Show)


-- | 会計期間を締める。直前の期間が締められていなければ締められない。
closeMonth
    :: ClosingContext
    -> CloseId
    -> FY.PeriodId
    -> CloseReportIds
    -> [Ack]
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
closeMonth context i period ids acks state reports = do
    current <- maybe (Left [UnknownPeriod period]) Right (find ((== period) . FY.periodId) periods)
    range <- closingRange (FY.periodStart current) (FY.periodEnd current)
    createClose context i (MonthlyPeriod period) range ids acks state reports $
        case reverse (takeWhile ((< FY.periodStart current) . FY.periodStart) periods) of
            previous : _
                | Set.notMember (FY.periodId previous) (closedPeriods state) ->
                    Left [PreviousPeriodOpen (FY.periodId previous)]
            _ -> Right []
    where
        periods = concatMap (toList . FY.periods) (FY.fiscalYears (closingYears context))


-- | 会計年度を締める。すべての期間が締められていなければ締められない。次の年度がなければ合わせて作る。
closeYear
    :: ClosingContext
    -> CloseId
    -> FY.FiscalYearId
    -> CloseReportIds
    -> [Ack]
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
closeYear context i year ids acks state reports = do
    current <- maybe (Left [UnknownFiscalYear year]) Right (find ((== year) . FY.fiscalYearId) years)
    range <- closingRange (FY.yearStart current) (FY.yearEnd current)
    createClose context i (AnnualPeriod year) range ids acks state reports $
        case filter (`Set.notMember` closedPeriods state) (map FY.periodId (toList (FY.periods current))) of
            [] -> addSuccessor context current
            open -> Left [YearHasOpenPeriods open]
    where
        years = FY.fiscalYears (closingYears context)


-- | 締めた年度の翌日から始まる 12 か月の年度。すでにあれば作らない。
addSuccessor :: ClosingContext -> FY.FiscalYear -> Either [ClosingError] [ClosingEffect]
addSuccessor context current
    | any ((== nextStart) . FY.yearStart) (FY.fiscalYears (closingYears context)) = Right []
    | otherwise =
        bimap
            (map NextFiscalYearError)
            (pure . ClosingPeriod)
            (FY.decide (FY.AddFiscalYear nextStart nextEnd) (closingYears context))
    where
        nextStart = addDays 1 (FY.yearEnd current)
        nextEnd = addDays (-1) (addGregorianMonthsClip 12 nextStart)


closingRange :: Day -> Day -> Either [ClosingError] DateRange
closingRange start end = maybe (Left [InvalidCloseRange]) Right (mkDateRange start end)


createClose
    :: ClosingContext
    -> CloseId
    -> CloseTarget
    -> DateRange
    -> CloseReportIds
    -> [Ack]
    -> ClosingState
    -> Report.ReportState
    -> Either [ClosingError] [ClosingEffect]
    -> Either [ClosingError] [ClosingEffect]
createClose context i target coverage requested acks state@(ClosingState closings) reports validateOrder
    | not (null blocking) = Left [CloseBlocked blocking]
    | not (null pending) = Left [Unacknowledged pending]
    | Just existing <- find ((== target) . closeTarget) (activeClosures state) =
        Left [AlreadyClosed (closeId existing)]
    | Map.member i closings = Left [DuplicateCloseId i]
    | otherwise = do
        orderEvents <- validateOrder
        (ids, reportEvents) <- prepareReports context coverage requested reports
        let
            sequenceNo =
                1 + maximum (0 : [closeSequence close | close <- Map.elems closings, closeTarget close == target])
        let
            record = PeriodClose i target coverage sequenceNo checks acks (policiesFor context coverage) ids Active
        let
            event = case target of MonthlyPeriod _ -> PeriodClosed record; AnnualPeriod _ -> FiscalYearClosed record
        pure (ClosingChanged event : reportEvents <> orderEvents)
    where
        checks = readinessFor context coverage
        acknowledged = Set.fromList [key | Ack key _ <- acks]
        blocking = filter (isBlocking . checkStatus) checks
        pending =
            [ result
            | result <- checks
            , requiresAcknowledgement (checkStatus result)
            , Set.notMember (checkId result) acknowledged
            ]


prepareReports
    :: ClosingContext
    -> DateRange
    -> CloseReportIds
    -> Report.ReportState
    -> Either [ClosingError] ([Report.ReportId], [ClosingEffect])
prepareReports context range (CloseReportIds trial balance income) state = do
    (_, ids, events) <- foldM collect (state, [], []) requested
    pure (reverse ids, reverse events)
    where
        snapshots = (reportContext context) {Report.snapshotPolicies = policiesFor context range}
        spec kind scope =
            Report.ReportSpec
                kind
                scope
                Report.PostedOnly
                (Report.snapshotTransaction snapshots)
                Report.currentSpecificationVersion
        asOf = Report.AsOfDay (rangeEnd range)
        requested =
            [ (trial, spec Report.TrialBalance asOf)
            , (balance, spec Report.BalanceSheet asOf)
            , (income, spec Report.IncomeStatement (Report.During range))
            ]
        collect (working, ids, events) (i, specification) =
            case Report.finalize snapshots i specification working of
                Left failure -> Left [ClosingReportError failure]
                Right (Report.ExistingReport existing) -> Right (working, existing : ids, events)
                Right (Report.NewReport event) -> Right (Report.applyEvent working event, i : ids, ClosingReport event : events)
