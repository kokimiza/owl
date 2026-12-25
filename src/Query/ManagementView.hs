{- | 管理会計画面の組み立て（設計書 6.24.5〜6.24.7）。

予算予実・費用配賦・資金繰り予測を、対象期間・科目・部門・
予算と版の選択で絞り込める形に帳簿状態から導出する。予測は
未消込明細・消込履歴・現金残高から入力を組み立て、モデル名・
学習期間と件数・バックテスト・採用可否・前提と警告を併せて返す。
-}
module Query.ManagementView
    ( managementOccurrences
    , managementReversals
    , ManagementSelection (..)
    , defaultSelection
    , ManagementOptions (..)
    , managementOptions
    , BudgetReport (..)
    , budgetReport
    , selectedBudget
    , allocationReports
    , ForecastReport (..)
    , ForecastBandRow (..)
    , CounterpartyEffect (..)
    , ModelReport (..)
    , ModelKind (..)
    , ForecastReportWarning (..)
    , DetailKind (..)
    , forecastReport
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List
    ( find
    , sort
    , sortOn
    , unsnoc
    )
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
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
    , bookEvidence
    , bookLedger
    , bookManagement
    )
import Domain.Book.Account
    ( AccountId
    , AccountType (..)
    , accountId
    , accountType
    , code
    , deriveNormalSide
    , findAccount
    , findAllAccounts
    , name
    , openItem
    , postable
    )
import Domain.Book.Context (managementContext)
import Domain.Book.StandardChart (StandardGroup (..), findStandardGroup)
import Domain.Clearing
    ( ClearingStatus (..)
    , allocatedAmount
    , allocationList
    , appliedOn
    , clearingStatus
    , findAllClearings
    , origination
    )
import Domain.Ledger.JournalEntry
    ( accountingDate
    , entryId
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineNo
    , lineSide
    )
import Domain.Management
    ( Budget
    , BudgetCellKey (..)
    , BudgetEdition (..)
    , budgetEditions
    , budgetFiscalYear
    , budgetId
    , departmentContent
    , departmentId
    , departmentName
    , effectiveTags
    , findAllAllocations
    , findAllBudgets
    , findAllDepartments
    )
import Domain.Management.Tags
    ( BudgetId
    , DepartmentId
    , LineTags (tagDepartment)
    , PeriodKey
    , mkPeriodKey
    , periodKeyMonth
    , periodKeyOfDay
    , periodKeyYear
    )
import Domain.Master.Counterparty
    ( counterpartyContent
    , counterpartyName
    , findCounterparty
    )
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Money (..), functionalMoney, minor, toMoney)
import Query.AdvancedForecast
    ( BstsForecast (..)
    , BstsSpec (..)
    , GroupObservation (..)
    , HierarchicalHazardFit (..)
    , fitBsts
    , fitHierarchicalHazard
    )
import Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , allocationPreview
    )
import Query.BudgetVarianceView
    ( BudgetCategoryTotal
    , BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    , budgetVarianceView
    , categoryTotals
    , normalSideAmount
    )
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
import Query.RecurringView (RecurringOccurrenceView, attentionOccurrences, recurringView)
import Query.ReversalView (ReversalPlanView, attentionReversals, reversalView)


-- | 管理会計の照会の絞り込み（画面で選んでいる対象）。'Nothing' は絞り込まない（全件）。
data ManagementSelection = ManagementSelection {
    selPeriod :: Maybe PeriodKey
    , selAccount :: Maybe AccountId
    , selDepartment :: Maybe DepartmentId
    , selBudget :: Maybe BudgetId
    , selEdition :: Maybe Int
    }
    deriving stock (Eq, Show)


defaultSelection :: ManagementSelection
defaultSelection = ManagementSelection Nothing Nothing Nothing Nothing Nothing


-- | 画面で選べる対象（期間・科目・部門）。名前付きで返す。
data ManagementOptions = ManagementOptions {
    moPeriods :: [PeriodKey]
    , moAccounts :: [(AccountId, Text)]
    , moDepartments :: [(DepartmentId, Text)]
    }
    deriving stock (Eq, Show)


managementOptions :: Day -> BookState -> ManagementOptions
managementOptions today state =
    ManagementOptions {
        moPeriods = sort (nubOrd (periodKeyOfDay today : budgetPeriods <> entryPeriods))
        , moAccounts =
            sortOn
                snd
                [ (accountId account, code account <> " " <> name account)
                | account <- findAllAccounts (bookChart state)
                , postable account
                ]
        , moDepartments =
            [ (departmentId department, departmentName (departmentContent department))
            | department <- findAllDepartments (bookManagement state)
            ]
        }
    where
        budgetPeriods =
            [ bcPeriod cell
            | budget <- findAllBudgets (bookManagement state)
            , edition <- editionsOf budget
            , cell <- Map.keys (beCells edition)
            ]
        editionsOf budget = case budgetEditions budget of
            first :| rest -> first : rest
        entryPeriods =
            [ periodKeyOfDay (accountingDate entry)
            | entry <- findPostedEntries (bookLedger state)
            ]


-- 予算予実 --------------------------------------------------------------------

data BudgetReport = BudgetReport {
    brView :: Maybe BudgetVarianceView
    , brRows :: [BudgetVarianceRow]
    -- ^ 期間・科目・部門で絞り込んだ行。
    , brTotals :: [BudgetCategoryTotal]
    -- ^ 絞り込み後の区分別集計。
    , brMonthly :: [(PeriodKey, Integer, Integer)]
    -- ^ 絞り込み後の期間ごとの（期間・予算・実績）。推移の材料。
    }
    deriving stock (Eq, Show)


{- | 見ている予算：選んだ予算。選んでいないか、選んだものがなければ、会計年度が最も新しい予算。
表と版の選択が同じ予算を指すよう、ここだけで決める。
-}
selectedBudget :: ManagementSelection -> BookState -> Maybe Budget
selectedBudget selection state = find ((`elem` selBudget selection) . budgetId) budgets <|> latest
    where
        budgets = findAllBudgets (bookManagement state)
        latest = snd <$> unsnoc (sortOn (fiscalYear . budgetFiscalYear) budgets)
        fiscalYear (FiscalYearId text) = text


budgetReport :: ManagementSelection -> BookState -> BudgetReport
budgetReport selection state =
    case selectedBudget selection state of
        Nothing -> BudgetReport Nothing [] [] []
        Just budget ->
            case budgetVarianceView state (budgetId budget) (selEdition selection) False of
                Nothing -> BudgetReport Nothing [] [] []
                Just view ->
                    let
                        -- 予算予実の対象は収益・費用（損益）だけ。現金・売掛金・
                        -- 未払金などの貸借対照表科目は、予算0の行として混ぜない
                        -- （残高の増減は予実差異ではない）。
                        rows =
                            filter
                                ( \row ->
                                    matches row
                                        && bvrAccountType row `elem` [Just Income, Just Expense]
                                )
                                (bvvRows view)
                    in
                        BudgetReport {
                            brView = Just view
                            , brRows = rows
                            , brTotals = categoryTotals rows
                            , brMonthly = monthlyOf rows
                            }
    where
        matches row =
            maybe True (== bcPeriod (bvrCell row)) (selPeriod selection)
                && maybe True (== bcAccount (bvrCell row)) (selAccount selection)
                && maybe True (\department -> bvrDepartmentId row == Just department) (selDepartment selection)
        monthlyOf rows =
            sortOn
                (\(period, _, _) -> period)
                [ ( period
                  , sum [bvrBudget row | row <- rows, bcPeriod (bvrCell row) == period]
                  , sum [bvrActual row | row <- rows, bcPeriod (bvrCell row) == period]
                  )
                | period <- nubOrd (map (bcPeriod . bvrCell) rows)
                ]


-- 費用配賦 --------------------------------------------------------------------

{- | 選択期間（なければ当月）の配賦を規則ごとに組み立てる。
科目の選択は配賦元科目で、部門の選択は配賦先で絞る。
-}
allocationReports
    :: Day -> ManagementSelection -> BookState -> [AllocationReport]
allocationReports today selection state =
    [ filtered
    | rule <- findAllAllocations (bookManagement state)
    , let
        report = allocationPreview state period rule
    , maybe True (\account -> alrSourceAccountCode report == accountCodeOf account) (selAccount selection)
    , let
        filtered = case selDepartment selection of
            Nothing -> report
            Just department ->
                report {
                    alrRows =
                        [ row
                        | row <- alrRows report
                        , alrDepartmentId row == Just department
                        ]
                    }
    ]
    where
        period = maybe (periodKeyOfDay today) id (selPeriod selection)
        accountCodeOf account =
            case [code found | found <- findAllAccounts (bookChart state), accountId found == account] of
                found : _ -> found
                [] -> mempty


-- 資金繰り予測 ----------------------------------------------------------------

data ModelKind = SurvivalModel | HierarchicalModel | BstsModel
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ForecastReportWarning
    = -- | 決済済みの学習データが不足している（件数）。
      InsufficientSettledWarning Int
    | -- | 取引先の学習データが少ない（名前・件数）。
      SparseCounterpartyWarning Text Int
    | -- | モデルの推定に失敗した。
      ModelFitFailedWarning
    | -- | 定期取引などの予定入出金は予測に含めていない。
      ScheduledFlowsExcludedWarning
    | -- | 階層ベイズは検証未実施のため参考表示（既定にしない）。
      HierarchicalReferenceOnlyWarning
    | -- | BSTSの月次系列が短い（件数）。
      BstsInsufficientWarning Int
    | -- | 未消込明細がない。
      NoOpenItemsWarning
    deriving stock (Eq, Show)


-- | 詳細に下げる内部の量（画面の主表示には出さない）。
data DetailKind
    = SigmaDetail
    | DrawsDetail
    | RunsDetail
    | LogLikelihoodDetail
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ForecastBandRow = ForecastBandRow {
    fbrDate :: Day
    , fbrMedian :: Integer
    , fbrLower :: Integer
    -- ^ 80%区間の下限。
    , fbrUpper :: Integer
    -- ^ 80%区間の上限。
    , fbrActual :: Maybe Integer
    -- ^ 同じ尺度で重ねる直近の実績残高（予測行では 'Nothing'）。
    }
    deriving stock (Eq, Show)


data CounterpartyEffect = CounterpartyEffect {
    ceName :: Text
    , ceExpectedDays :: Double
    -- ^ 平均回収日数への翻訳（モデルから導出）。
    , ceDelayProbability :: Double
    -- ^ 30日を超えて遅れる確率への翻訳。
    , ceObservedDays :: Maybe Double
    -- ^ 実績の平均回収日数。
    , ceCount :: Int
    -- ^ 決済済みの件数。
    }
    deriving stock (Eq, Show)


data ModelReport = ModelReport {
    mrKind :: ModelKind
    , mrTrainingFrom :: Maybe Day
    , mrTrainingTo :: Maybe Day
    , mrTrainingCount :: Int
    , mrBacktestMae :: Maybe Double
    -- ^ バックテストの平均絶対誤差（円）。
    , mrBaselineMae :: Maybe Double
    -- ^ 期日ベース基準の平均絶対誤差（円）。
    , mrCoverage :: Maybe Double
    -- ^ 80%区間の被覆率。
    , mrAdoptable :: Maybe Bool
    -- ^ 採用可否。検証できなければ 'Nothing'（既定にしない）。
    , mrWarnings :: [ForecastReportWarning]
    }
    deriving stock (Eq, Show)


data ForecastReport = ForecastReport {
    frOrigin :: Day
    , frHorizonWeeks :: Int
    , frOpeningCash :: Integer
    -- ^ 基準日の現金・預金残高（円）。
    , frProbabilistic :: Bool
    -- ^ 確率的な予測を出せたか（出せなければ期日ベースのみ）。
    , frBands :: [ForecastBandRow]
    , frBaseline :: [(Day, Integer)]
    -- ^ 期日ベースの推計（比較の基準）。
    , frActualCash :: [(Day, Integer)]
    -- ^ 直近の現金残高の実績（週次）。
    , frExpectedCollections :: Integer
    -- ^ 予測期間内の期待回収額（円）。
    , frOpenItemCount :: Int
    , frReceivableTotal :: Integer
    , frPayableTotal :: Integer
    , frShortfallProbability :: Maybe Double
    -- ^ 現金残高が下限を割る確率。
    , frFloor :: Integer
    , frModels :: [ModelReport]
    , frCounterpartyEffects :: [CounterpartyEffect]
    , frBstsBands :: [(PeriodKey, Double, Double, Double)]
    -- ^ 月次純現金収支の（対象年月・80%区間下限・中央値・上限）。
    , frBstsActual :: [(PeriodKey, Double)]
    , frDetail :: [(DetailKind, Double)]
    , frWarnings :: [ForecastReportWarning]
    }
    deriving stock (Eq, Show)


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
            Just period -> min today (periodEndDay period)
            Nothing -> today
        periodEndDay period =
            addDays
                (-1)
                ( case addMonths 1 period of
                    Just next ->
                        fromGregorian (periodKeyYear next) (periodKeyMonth next) 1
                    Nothing ->
                        fromGregorian (periodKeyYear period) (periodKeyMonth period) 28
                )
        addMonths count period =
            let
                total =
                    periodKeyYear period * 12
                        + fromIntegral (periodKeyMonth period - 1)
                        + count
            in
                mkPeriodKey (total `div` 12) (fromIntegral (total `mod` 12) + 1)
        entries = findPostedEntries (bookLedger state)
        accountOf line = findAccount (lineAccount line) (bookChart state)
        counterpartyNameOf line =
            counterpartyName . counterpartyContent
                <$> (lineCounterparty line >>= flip findCounterparty (bookCounterparties state))
        -- 消込の充当（有効なものだけ）：発生明細ごとの消込額と最終適用日
        clearedAsOf asOf lineKey =
            Map.fromListWith
                (\(amountA, dayA) (amountB, dayB) -> (amountA + amountB, max dayA dayB))
                [ ( origination allocation
                  , (minor (toMoney (allocatedAmount allocation)), appliedOn clearing)
                  )
                | clearing <- findAllClearings (bookClearing state)
                , clearingStatus clearing == Active
                , appliedOn clearing <= asOf
                , allocation <- allocationList clearing
                ]
                Map.!? lineKey
        -- 発生側（消込対象科目の通常残高側）明細
        originations =
            [ (entry, line, account)
            | entry <- entries
            , line <- journalLines entry
            , Just account <- [accountOf line]
            , openItem account
            , lineSide line == deriveNormalSide account
            , maybe True (== lineAccount line) (selAccount selection)
            , maybe
                True
                (\department -> tagDepartment (effectiveTags (bookManagement state) entry line) == Just department)
                (selDepartment selection)
            ]
        lineKeyOf entry line = LineId (entryId entry) (lineNo line)
        lineAmountOf line = minor (toMoney (lineAmount line))
        -- 指定日時点の未消込明細（予測の入力）
        itemsAsOf asOf =
            [ ForecastItem {
                fiId = ""
                , fiAmount =
                    if accountType account == Liability
                        then negate remaining
                        else remaining
                , fiAge = max 0 (fromIntegral (diffDays asOf (accountingDate entry)))
                , fiDueIn = dueInWeeks asOf line
                , fiCovariates = []
                , fiCounterparty = counterpartyNameOf line
                }
            | (entry, line, account) <- originations
            , accountingDate entry <= asOf
            , let
                cleared =
                    maybe 0 fst (clearedAsOf asOf (lineKeyOf entry line))
                remaining = lineAmountOf line - cleared
            , remaining > 0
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
                , soAmount = lineAmountOf line
                , soDuration = duration
                , soSettled = settled
                , soCovariates = []
                }
            | (entry, line, _account) <- originations
            , accountingDate entry <= asOf
            , let
                clearedInfo = clearedAsOf asOf (lineKeyOf entry line)
                cleared = maybe 0 fst clearedInfo
                settled = cleared >= lineAmountOf line
                endDay =
                    if settled
                        then maybe asOf snd clearedInfo
                        else asOf
                duration =
                    max 1 (fromIntegral (diffDays endDay (accountingDate entry)))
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
        trainingDates =
            [ accountingDate entry
            | (entry, _line, _account) <- originations
            , accountingDate entry <= origin
            ]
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
                , Just period <- [addMonths offset final]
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


-- | 定期取引のタブに並べる回。
managementOccurrences :: Day -> BookState -> [RecurringOccurrenceView]
managementOccurrences today state =
    attentionOccurrences
        (recurringView today (managementContext state) (bookManagement state) (bookEvidence state))


-- | 期首の取崩しのタブに並べる予定。
managementReversals :: Day -> BookState -> [ReversalPlanView]
managementReversals today state =
    attentionReversals (reversalView today (bookManagement state) (bookLedger state))
