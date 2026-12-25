-- | 資金繰り予測の組み立て
module Query.ManagementView.Forecast
    ( forecastReport
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn, unsnoc)
import Data.Maybe
    ( fromMaybe
    , isJust
    , mapMaybe
    )
import Data.Time.Calendar
    ( Day
    , addDays
    , diffDays
    , fromGregorian
    )

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
    ( BookState
    , bookChart
    , bookClearing
    , bookCounterparties
    , bookLedger
    , bookManagement
    )
import Domain.Book.Account (AccountType (..), accountType)
import Domain.Book.StandardChart (StandardGroup (..), findStandardGroup)
import Domain.Clearing
    ( OpenItemKind (..)
    , Outstanding (..)
    , isSettled
    , outstandingOn
    , outstandingRemaining
    )
import Domain.Ledger.JournalEntry
    ( accountingDate
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    )
import Domain.Management (effectiveTags)
import Domain.Management.Tags
    ( LineTags (tagDepartment)
    , periodKeyEnd
    , periodKeyMonth
    , periodKeyOfDay
    , periodKeyYear
    , shiftPeriodKey
    )
import Domain.Master.Counterparty
    ( counterpartyContent
    , counterpartyName
    , findCounterparty
    )
import Domain.Shared.Money (Money (..), functionalMoney, minor, toMoney)
import Query.AdvancedForecast
    ( BstsForecast (..)
    , BstsSpec (..)
    , GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitBsts
    , fitHierarchicalHazard
    )
import Query.BudgetVarianceView (normalSideAmount)
import Query.Forecast
    ( BacktestCase (..)
    , CashFlowForecastView (..)
    , ForecastItem (..)
    , ForecastSpec (..)
    , ForecastStep (..)
    , ForecastValidationView (..)
    , ForecastWarning (..)
    , LiquidityRisk (..)
    , Quantiles (..)
    , SettlementObservation (..)
    , cashFlowForecast
    , fitDiscreteSurvival
    , fittedLogLikelihood
    , forecastValidation
    , settleWithin
    )
import Query.ManagementView.ForecastReport
import Query.ManagementView.Selection


{- | 資金繰り予測の組み立て。

対象は現金・預金残高（科目コード 1011・1012、月次ダッシュボードと
同じ約束）。未消込明細は消込対象科目の通常残高側明細で未消込残高が
正のもの、学習データは消込履歴から作る（完全に消し込まれた明細は
決済済み、一部消込・未消込は打切り）。部門・科目の選択は未消込と
学習データの両方に効かせ、期間の選択は予測基準日をその月末
（未来なら今日）にする。定期取引などの予定入出金は含めず、
その旨を必ず警告する。
-}
forecastReport :: Day -> ManagementSelection -> BookState -> ForecastReport
forecastReport today selection state =
    ForecastReport {
        frOrigin = origin
        , frHorizonWeeks = horizonWeeks
        , frOpeningCash = openingCash
        , frProbabilistic = cfvProbabilistic view
        , frBands = bands
        , frBaseline = cfvBaseline view
        , frActualCash = actualCash
        , frExpectedCollections = expectedCollections
        , frOpenItemCount = length items
        , frReceivableTotal = sum [fiAmount item | item <- items, fiAmount item > 0]
        , frPayableTotal = negate (sum [fiAmount item | item <- items, fiAmount item < 0])
        , frShortfallProbability =
            if cfvProbabilistic view
                then Just (lrShortfallProbability (cfvLiquidity view))
                else Nothing
        , frFloor = 0
        , frModels = [survivalReport, hierarchicalReport, bstsReport]
        , frCounterpartyEffects = counterpartyEffects
        , frBstsBands = bstsBands
        , frBstsActual = bstsActual
        , frDetail = detail
        , frWarnings = warnings
        }
    where
        horizonWeeks = 12
        origin = case selPeriod selection of
            Just period -> min today (periodKeyEnd period)
            Nothing -> today
        entries = findPostedEntries (bookLedger state)
        counterpartyNameOf line =
            counterpartyName . counterpartyContent
                <$> (lineCounterparty line >>= flip findCounterparty (bookCounterparties state))
        -- 指定日の時点の、発生側の未消込管理の明細（選んだ科目・部門のもの）
        originationsOn asOf =
            [ item
            | item <- outstandingOn (bookChart state) (bookLedger state) (bookClearing state) asOf
            , outstandingKind item == Origination
            , let
                line = outstandingJournalLine item
            , maybe True (== lineAccount line) (selAccount selection)
            , maybe
                True
                ( \department ->
                    tagDepartment (effectiveTags (bookManagement state) (outstandingEntry item) line) == Just department
                )
                (selDepartment selection)
            ]
        ageOn asOf item = diffDays asOf (accountingDate (outstandingEntry item))
        -- 指定日時点の未消込明細（予測の入力）
        itemsAsOf asOf =
            [ ForecastItem {
                fiId = ""
                , fiAmount =
                    if accountType (outstandingAccount item) == Liability
                        then negate (outstandingRemaining item)
                        else outstandingRemaining item
                , fiAge = max 0 (fromIntegral (ageOn asOf item))
                , fiDueIn = dueInWeeks asOf (outstandingJournalLine item)
                , fiCovariates = []
                , fiCounterparty = counterpartyNameOf (outstandingJournalLine item)
                }
            | item <- originationsOn asOf
            , not (isSettled item)
            ]
        dueInWeeks asOf line = case lineDueDate line of
            -- 期日が記録されていない明細は、期日ベースでは4週間後とみなす
            Nothing -> 4
            Just due ->
                let
                    days = diffDays due asOf
                in
                    if days > 0
                        then fromIntegral ((days - 1) `div` 7 + 1)
                        else fromIntegral (days `div` 7)
        -- 指定日時点の学習データ（決済済みと打切り）
        trainingAsOf asOf =
            [ SettlementObservation {
                soId = ""
                , soCounterparty = counterpartyNameOf line
                , soAmount = minor (toMoney (lineAmount line))
                , soDuration = max 1 (fromIntegral (ageOn endDay item))
                , soSettled = isSettled item
                , soCovariates = []
                }
            | item <- originationsOn asOf
            , let
                line = outstandingJournalLine item
                endDay = if isSettled item then fromMaybe asOf (outstandingLastSettledOn item) else asOf
            ]
        training = trainingAsOf origin
        settledTraining = filter soSettled training
        items = itemsAsOf origin
        -- 現金・預金残高
        cashAccounts = findStandardGroup CashAndEquivalents (bookChart state)
        cashBalanceAsOf asOf =
            sum
                [ normalSideAmount state line
                | entry <- entries
                , accountingDate entry <= asOf
                , line <- journalLines entry
                , Set.member (lineAccount line) cashAccounts
                ]
        openingCash = cashBalanceAsOf origin
        hasCashEntries =
            any
                ( \entry ->
                    any
                        (\line -> Set.member (lineAccount line) cashAccounts)
                        (journalLines entry)
                )
                entries
        actualCash
            | hasCashEntries =
                [ (day, cashBalanceAsOf day)
                | weeksAgo <- [11, 10 .. 0]
                , let
                    day = addDays (-7 * weeksAgo) origin
                ]
            | otherwise = []
        runs
            | length items > 200 = 300
            | length items > 50 = 600
            | otherwise = 1000
        specFor asOf horizon =
            ForecastSpec {
                fsBaseTx = Nothing
                , fsOrigin = asOf
                , fsHorizon = horizon
                , fsStep = WeekStep
                , fsFloor = functionalMoney 0
                , fsRuns = runs
                , fsSeed = 20261220
                , fsModel = "discrete-survival"
                , fsLevels = [4 / 5]
                }
        view =
            cashFlowForecast
                (specFor origin horizonWeeks)
                (functionalMoney openingCash)
                Nothing
                training
                items
                []
        bands =
            [ ForecastBandRow {
                fbrDate = day
                , fbrMedian = qMedian quantiles
                , fbrLower = lower
                , fbrUpper = upper
                , fbrActual = Nothing
                }
            | (day, quantiles) <- cfvBands view
            , let
                (lower, upper) =
                    case [interval | interval@(level, _, _) <- qIntervals quantiles, level == 4 / 5] of
                        (_, lo, hi) : _ -> (lo, hi)
                        [] -> (qMedian quantiles, qMedian quantiles)
            ]
        fitResult = fitDiscreteSurvival training
        expectedCollections = case fitResult of
            Right model
                | cfvProbabilistic view ->
                    round
                        ( sum
                            [ fromIntegral (fiAmount item)
                                * settleWithin model (fiAge item) (horizonWeeks * 7) []
                            | item <- items
                            , fiAmount item > 0
                            ]
                        )
            _ ->
                sum
                    [ fiAmount item
                    | item <- items
                    , fiAmount item > 0
                    , fiDueIn item <= horizonWeeks
                    ]
        -- バックテスト（過去の起点で、その時点の情報だけから予測する）
        backtestCases =
            [ BacktestCase {
                bcOrigin = pastOrigin
                , bcSpec = specFor pastOrigin 4
                , bcOpening = functionalMoney (cashBalanceAsOf pastOrigin)
                , bcTraining = trainingAsOf pastOrigin
                , bcItems = itemsAsOf pastOrigin
                , bcScheduled = []
                , bcActual =
                    [ cashBalanceAsOf (addDays (fromIntegral (7 * step)) pastOrigin)
                    | step <- [1 .. 4 :: Int]
                    ]
                }
            | weeksAgo <- [12, 8, 4]
            , let
                pastOrigin = addDays (-7 * weeksAgo) origin
            , not (null (trainingAsOf pastOrigin))
            ]
        validation = forecastValidation backtestCases
        trainingDates = map (accountingDate . outstandingEntry) (originationsOn origin)
        trainingFrom = if null trainingDates then Nothing else Just (minimum trainingDates)
        trainingTo = if null trainingDates then Nothing else Just origin
        survivalReport =
            ModelReport {
                mrKind = SurvivalModel
                , mrTrainingFrom = trainingFrom
                , mrTrainingTo = trainingTo
                , mrTrainingCount = length training
                , mrBacktestMae =
                    if null backtestCases then Nothing else Just (fvvMae validation)
                , mrBaselineMae =
                    if null backtestCases
                        then Nothing
                        else Just (fvvBaselineMae validation)
                , mrCoverage =
                    if null backtestCases then Nothing else Just (fvvCoverage validation)
                , mrAdoptable =
                    if null backtestCases
                        then Nothing
                        else Just (fvvAdoptable validation)
                , mrWarnings =
                    [ InsufficientSettledWarning (length settledTraining)
                    | length settledTraining < 20
                    ]
                        <> [ModelFitFailedWarning | isLeft fitResult, length settledTraining >= 20]
                }
        isLeft (Left _) = True
        isLeft (Right _) = False
        -- 階層ベイズ（取引先の変量効果を平均回収日数と遅延確率へ翻訳）
        groupObservations =
            [ GroupObservation name week event []
            | observation <- training
            , Just name <- [soCounterparty observation]
            , let
                weeks = max 1 ((soDuration observation + 6) `div` 7)
            , week <- [1 .. weeks]
            , let
                event = soSettled observation && week == weeks
            ]
        hierarchicalFit
            | length (nubOrd (mapMaybe soCounterparty settledTraining)) >= 2
            , length settledTraining >= 10
            , length groupObservations <= 20000 =
                fitHierarchicalHazard 20261220 2000 groupObservations
            | otherwise = Nothing
        counterpartyEffects = case hierarchicalFit of
            Nothing -> []
            Just fit ->
                [ CounterpartyEffect {
                    ceName = name
                    , ceExpectedDays = 7 / weeklyHazard
                    , ceDelayProbability = (1 - weeklyHazard) ** (30 / 7)
                    , ceObservedDays =
                        if null durations
                            then Nothing
                            else
                                Just
                                    ( fromIntegral (sum durations)
                                        / fromIntegral (length durations)
                                    )
                    , ceCount = length durations
                    }
                | (name, effect) <- sortOn fst (hhGroupEffects fit)
                , let
                    weeklyHazard =
                        max 0.0001 (min 0.9999 (1 - exp (negate (exp (hhIntercept fit + effect)))))
                    durations =
                        [ soDuration observation
                        | observation <- settledTraining
                        , soCounterparty observation == Just name
                        ]
                ]
        hierarchicalReport =
            ModelReport {
                mrKind = HierarchicalModel
                , mrTrainingFrom = trainingFrom
                , mrTrainingTo = trainingTo
                , mrTrainingCount = length settledTraining
                , mrBacktestMae = Nothing
                , mrBaselineMae = Nothing
                , mrCoverage = Nothing
                , mrAdoptable = Nothing
                , mrWarnings =
                    [HierarchicalReferenceOnlyWarning | isJust hierarchicalFit]
                        <> [ InsufficientSettledWarning (length settledTraining)
                           | length settledTraining < 10
                           ]
                }
        -- BSTS（月次純現金収支）
        monthlyCash =
            Map.toList $
                Map.fromListWith
                    (+)
                    [ ( periodKeyOfDay (accountingDate entry)
                      , normalSideAmount state line
                      )
                    | entry <- entries
                    , accountingDate entry <= origin
                    , line <- journalLines entry
                    , Set.member (lineAccount line) cashAccounts
                    ]
        completeMonths =
            [ (period, amount)
            | (period, amount) <- monthlyCash
            , period < periodKeyOfDay origin
            ]
        cashSeries = map (fromIntegral . snd) completeMonths
        lastMonth = fst . snd <$> unsnoc completeMonths
        seasonalPeriod = if length cashSeries >= 24 then 12 else 1
        bstsFit
            | length cashSeries >= 8 =
                fitBsts
                    (BstsSpec seasonalPeriod 3 20261220 500)
                    cashSeries
            | otherwise = Nothing
        bstsBands = case (bstsFit, lastMonth) of
            (Just fit, Just final) ->
                [ (period, lower, median, upper)
                | (offset, (lower, median, upper)) <-
                    zip [1 ..] (bfQuantiles fit)
                , let
                    period = shiftPeriodKey offset final
                ]
            _ -> []
        bstsActual =
            [ (period, fromIntegral amount)
            | (period, amount) <- drop (max 0 (length completeMonths - 12)) completeMonths
            ]
        -- 最後の 3 か月を検証に取り置き、残りで学習する
        (trainSeries, actualSeries) = splitAt (length cashSeries - 3) cashSeries
        bstsHoldout = case unsnoc trainSeries of
            Just (_, naive)
                | length cashSeries >= 11 ->
                    case fitBsts (BstsSpec seasonalPeriod 3 20261220 500) trainSeries of
                        Just fit ->
                            let
                                medians = [median | (_, median, _) <- bfQuantiles fit]
                                maeOf predictions =
                                    sum (zipWith (\a b -> abs (a - b)) predictions actualSeries)
                                        / 3
                            in
                                Just (maeOf medians, maeOf (replicate 3 naive))
                        Nothing -> Nothing
            _ -> Nothing
        bstsReport =
            ModelReport {
                mrKind = BstsModel
                , mrTrainingFrom =
                    case completeMonths of
                        (period, _) : _ ->
                            Just (fromGregorian (periodKeyYear period) (periodKeyMonth period) 1)
                        [] -> Nothing
                , mrTrainingTo =
                    (\period -> fromGregorian (periodKeyYear period) (periodKeyMonth period) 1) <$> lastMonth
                , mrTrainingCount = length cashSeries
                , mrBacktestMae = fst <$> bstsHoldout
                , mrBaselineMae = snd <$> bstsHoldout
                , mrCoverage = Nothing
                , mrAdoptable = (\(mae, naive) -> mae < naive) <$> bstsHoldout
                , mrWarnings =
                    [BstsInsufficientWarning (length cashSeries) | not (isJust bstsFit)]
                }
        detail =
            [(RunsDetail, fromIntegral runs)]
                <> [ (LogLikelihoodDetail, fittedLogLikelihood model)
                   | Right model <- [fitResult]
                   ]
                <> case hierarchicalFit of
                    Just fit ->
                        [ (SigmaDetail, hhSigma fit)
                        , (DrawsDetail, fromIntegral (hhDraws fit))
                        ]
                    Nothing -> []
        warnings =
            [ScheduledFlowsExcludedWarning]
                <> [NoOpenItemsWarning | null items]
                <> [ InsufficientSettledWarning (length settledTraining)
                   | length settledTraining < 20
                   ]
                <> [ SparseCounterpartyWarning name count
                   | SparseCounterparty name count <- cfvWarnings view
                   ]
                <> [ModelFitFailedWarning | ModelFitFailed _ <- cfvWarnings view]
                <> [HierarchicalReferenceOnlyWarning | isJust hierarchicalFit]
                <> [BstsInsufficientWarning (length cashSeries) | not (isJust bstsFit)]
