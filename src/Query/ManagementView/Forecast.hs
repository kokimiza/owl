-- | 資金繰り予測の組み立て（設計書 6.24.7）。
module Query.ManagementView.Forecast
    ( forecastReport
    , forecastReportOn
    )
where

import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)

import Domain.Book (BookState)
import Domain.Book.PlannedCash (PlannedCash (plannedClaims))
import Domain.Clearing (Outstanding (..))
import Domain.Ledger.JournalEntry (accountingDate)
import Domain.Management.Tags (periodKeyEnd)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Money (functionalMoney)
import Query.Forecast
import Query.ManagementView.Forecast.Basis
import Query.ManagementView.Forecast.Counterparty
import Query.ManagementView.Forecast.Covariate (counterpartyPast)
import Query.ManagementView.Forecast.Input
import Query.ManagementView.Forecast.Monthly
import Query.ManagementView.Forecast.Planned
import Query.ManagementView.ForecastReport
import Query.ManagementView.ForecastSetting
import Query.ManagementView.Selection


{- | 現金・預金の残高の、12 週先までの予測。

未消込明細は残りのあるもの、学習データは消込の履歴から作る（消し込み終えた明細は決済済み、残りのある明細は打切り）。
部門・科目の選択は、未消込明細と学習データの両方に効かせる。期間を選べば、予測の基準日をその月末
（未来なら今日）にする。定期取引と契約の予定（6.24.7.1）を加え、数えられなかったものを警告する。
-}
forecastReport :: Day -> ManagementSelection -> BookState -> ForecastReport
forecastReport today selection =
    forecastReportOn
        defaultForecastSetting
        (maybe today (min today . periodKeyEnd) (selPeriod selection))
        selection


-- | 計算の条件と基準日を指定した予測。
forecastReportOn :: ForecastSetting -> Day -> ManagementSelection -> BookState -> ForecastReport
forecastReportOn setting origin selection state =
    ForecastReport {
        frOrigin = origin
        , frHorizonWeeks = horizonWeeks
        , frOpeningCash = cashBalanceOn movements origin
        , frProbabilistic = cfvProbabilistic view
        , frBands = map bandRow (cfvBands view)
        , frBaseline = cfvBaseline view
        , frActualCash =
            [(day, cashBalanceOn movements day) | not (null movements), day <- map weeksBefore [11, 10 .. 0]]
        , frExpectedCollections = expectedCollections horizonWeeks view items
        , frOpenItemCount = length items
        , frReceivableTotal = sum (filter (> 0) (map fiAmount items))
        , frPayableTotal = negate (sum (filter (< 0) (map fiAmount items)))
        , frPlanned = plannedRows state planned
        , frEstimates = estimateRows nameOf (cfvModels view) allItems
        , frAssumedDues = assumedDueRows allItems
        , frShortfallProbability =
            if cfvProbabilistic view then Just (lrShortfallProbability (cfvLiquidity view)) else Nothing
        , frFloor = settingFloor setting
        , frRuns = runs
        , frSeed = settingSeed setting
        , frModels =
            [ (survivalReport cases) {
                mrWarnings =
                    tooFewSettled <> [ModelFitFailedWarning | isLeft fitted, settledCount >= minimumSettled]
                }
            , (unvalidated HierarchicalModel settledCount) {mrWarnings = counterpartyWarnings counterparties}
            , monthlyReport monthly
            ]
        , frCounterpartyEffects = counterpartyEffects counterparties
        , frBstsBands = monthlyBands monthly
        , frBstsActual = monthlyActual monthly
        , frDetail =
            [(RunsDetail, fromIntegral runs)]
                <> [(LogLikelihoodDetail, fittedLogLikelihood model) | Right model <- [fitted]]
                <> counterpartyDetail counterparties
        , frWarnings =
            plannedWarnings selection state planned
                <> [NoOpenItemsWarning | null items]
                <> tooFewSettled
                <> [sparseWarning nameOf sparse | SparseSettlement sparse <- cfvWarnings view]
                <> [ModelFitFailedWarning | ModelFitFailed _ <- cfvWarnings view]
                <> filter (== HierarchicalReferenceOnlyWarning) (counterpartyWarnings counterparties)
                <> mrWarnings (monthlyReport monthly)
        }
    where
        horizonWeeks = settingWeeks setting
        runs = fromMaybe (runsFor items) (settingRuns setting)
        weeksBefore n = addDays (-7 * n) origin
        movements = cashMovements state
        originations = receivablesAndPayables selection state
        historyOn day = settlementHistoryOn past state day (originations day)
        itemsOn day = forecastItemsOn past state day (originations day)
        past = counterpartyPast state (receivablesAndPayables defaultSelection state origin)
        history = historyOn origin
        items = itemsOn origin
        planned = plannedOn selection state horizonWeeks origin
        allItems = items <> claimItemsOn past state origin (originations origin) (plannedClaims planned)
        nameOf = counterpartyLabel state
        fitted = wholeModel (cfvModels view)
        settledCount = length (filter soSettled history)
        tooFewSettled = [InsufficientSettledWarning settledCount | settledCount < minimumSettled]
        specOn = forecastSpec setting runs
        view =
            cashFlowForecast
                (specOn origin horizonWeeks)
                (functionalMoney (cashBalanceOn movements origin))
                Nothing
                history
                allItems
                (scheduledFlows state origin planned)
        counterparties = counterpartyForecast nameOf history
        monthly = monthlyForecast (monthlyCashBefore origin movements)
        -- 過去の日に立ち、その時点の情報だけから 4 週先までを予測して、実績と比べる
        cases =
            [ BacktestCase {
                bcOrigin = day
                , bcSpec = specOn day 4
                , bcOpening = functionalMoney (cashBalanceOn movements day)
                , bcTraining = known
                , bcItems = itemsOn day <> claimItemsOn past state day (originations day) (plannedClaims expected)
                , bcScheduled = scheduledFlows state day expected
                , bcActual = [cashBalanceOn movements (addDays (7 * week) day) | week <- [1 .. 4]]
                }
            | day <- map weeksBefore [12, 8, 4]
            , let
                known = historyOn day
                expected = plannedOn selection state 4 day
            , not (null known)
            ]
        survivalReport backtests =
            (unvalidated SurvivalModel (length history)) {
                mrBacktestMae = validated fvvMae
                , mrBaselineMae = validated fvvBaselineMae
                , mrCoverage = validated fvvCoverage
                , mrAdoptable = validated fvvAdoptable
                }
            where
                validated :: (ForecastValidationView -> a) -> Maybe a
                validated figure = if null backtests then Nothing else Just (figure (forecastValidation backtests))
        trainingDays = map (accountingDate . outstandingEntry) (originations origin)
        unvalidated kind count =
            ModelReport {
                mrKind = kind
                , mrTrainingFrom = if null trainingDays then Nothing else Just (minimum trainingDays)
                , mrTrainingTo = if null trainingDays then Nothing else Just origin
                , mrTrainingCount = count
                , mrBacktestMae = Nothing
                , mrBaselineMae = Nothing
                , mrCoverage = Nothing
                , mrAdoptable = Nothing
                , mrWarnings = []
                }


-- | 模擬の回数。明細が多いほど減らし、画面を待たせない。
runsFor :: [ForecastItem] -> Int
runsFor items
    | length items > 200 = 300
    | length items > 50 = 600
    | otherwise = 1000


forecastSpec :: ForecastSetting -> Int -> Day -> Int -> ForecastSpec
forecastSpec setting runs origin weeks =
    ForecastSpec {
        fsBaseTx = Nothing
        , fsOrigin = origin
        , fsHorizon = weeks
        , fsStep = WeekStep
        , fsFloor = functionalMoney (settingFloor setting)
        , fsRuns = runs
        , fsSeed = settingSeed setting
        , fsModel = "discrete-survival"
        , fsLevels = [bandLevel]
        }


bandLevel :: Rational
bandLevel = 4 / 5


bandRow :: (Day, Quantiles) -> ForecastBandRow
bandRow (day, quantiles) =
    ForecastBandRow {
        fbrDate = day
        , fbrMedian = qMedian quantiles
        , fbrLower = lower
        , fbrUpper = upper
        , fbrActual = Nothing
        }
    where
        (lower, upper) = case [(lo, hi) | (level, lo, hi) <- qIntervals quantiles, level == bandLevel] of
            interval : _ -> interval
            [] -> (qMedian quantiles, qMedian quantiles)


-- | 予測の期間に入る見込みの額。確率的な予測を出せなければ、期日が期間の中にある債権の合計。
expectedCollections
    :: Int
    -> CashFlowForecastView
    -> [ForecastItem]
    -> Integer
expectedCollections horizonWeeks view items
    | cfvProbabilistic view =
        round (sum (map (expectedWithin (cfvModels view) (horizonWeeks * 7)) receivables))
    | otherwise = sum [fiAmount i | i <- receivables, fiDueIn i <= horizonWeeks]
    where
        receivables = filter ((> 0) . fiAmount) items


sparseWarning :: (CounterpartyId -> Text) -> SparseHistory -> ForecastReportWarning
sparseWarning nameOf = \case
    SparseByCounterparty i count -> SparseCounterpartyWarning (nameOf i) count
    SparseBySegment segment count -> SparseSegmentWarning segment count
