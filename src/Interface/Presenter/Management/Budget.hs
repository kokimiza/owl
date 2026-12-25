{- | プレゼンター：管理会計画面（設計書 6.24.5〜6.24.7）。

予算予実・費用配賦・資金繰り予測の読み取りモデルを、対象・期間・
単位・定義を明示した表・詳細・メーター・積み上げ棒・スパークライン・
予測区間の帯の材料にする。金額は桁区切りし、比率は%で示す。
内部の量（σ・drawsなど）は詳細にだけ出す。
-}
module Interface.Presenter.Management.Budget
    ( ManagementScreen (..)
    , presentManagement
    , percentText
    , signedPercentText
    )
where

import Data.Foldable (toList)
import Data.List (find, unsnoc)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Management (BasisKind (..), BudgetCellKey (..))
import Domain.Management.Tags (periodKeyMonth, periodKeyOfDay, periodKeyYear)
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Keys (hintParts, managementKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Catalog.Token
    ( decimalPoint
    , japaneseListSeparator
    , minusSign
    , percentSign
    , plusSign
    , spaceSeparator
    )
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Management.Budget (ManagementTab (..))
import Interface.Presenter.Management.Recurring (OccurrencePanel (..), presentOccurrencePanel)
import Interface.Presenter.Management.Reversal (presentReversalPanel)
import Query.AllocationView
    ( AllocationReport (..)
    , AllocationRow (..)
    , AllocationWarning (..)
    , BasisUnit (..)
    )
import Query.BudgetVarianceView
    ( BudgetCategoryTotal (..)
    , BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    , VarianceFavorability (..)
    )
import Query.ManagementView


data ManagementScreen = ManagementScreen {
    msTitle :: Text
    , msTabs :: [(Text, Bool)]
    , msContext :: [Text]
    -- ^ 対象・期間・単位・定義の明示（画面上部）。
    , msHeader :: [Text]
    , msRows :: [[Text]]
    , msDetails :: [[Text]]
    -- ^ 行ごとの詳細（選んだ行の下に示す）。
    , msEmpty :: Maybe Text
    , msMeters :: [(Text, Rational, Text)]
    -- ^ ラベル・比率・数値ラベル（100%超も数値で読める）。
    , msStacked :: [(Text, [(Text, Rational)])]
    -- ^ 構成比の積み上げ棒（題と、対象名・割合・金額の凡例）。
    , msSpark :: Maybe (Text, [Double], Text)
    -- ^ 推移（題・値・軸の説明）。
    , msBands :: [(Text, Double, Double, (Double, Double, Double), Maybe Double)]
    -- ^ 予測区間の帯（題・尺度下限・尺度上限・下限/中央値/上限・実績）。
    , msNotes :: [Text]
    -- ^ 集計・モデル・警告・前提などの注記。
    , msHelp :: [Text]
    , msDetailTitle :: Text
    }
    deriving stock (Eq, Show)


presentManagement
    :: Language
    -> Day
    -> ManagementTab
    -> ManagementSelection
    -> BookState
    -> ManagementScreen
presentManagement lang today tab selection state =
    case tab of
        BudgetTab' -> budgetScreen
        AllocationTab' -> allocationScreen
        ForecastTab' -> forecastScreen
        RecurringTab' -> recurringScreen
        ReversalTab' -> reversalScreen
    where
        say = managementText lang
        options = managementOptions today state
        tabs =
            [ (say TabBudget, tab == BudgetTab')
            , (say TabAllocation, tab == AllocationTab')
            , (say TabForecast, tab == ForecastTab')
            , (say TabRecurring, tab == RecurringTab')
            , (say TabReversal, tab == ReversalTab')
            ]
        selectionLine =
            say $
                CommonSelection
                    (maybe (say CommonAllSelection) periodText (selPeriod selection))
                    (selectionName (moAccounts options) (selAccount selection))
                    (selectionName (moDepartments options) (selDepartment selection))
        selectionName :: Eq a => [(a, Text)] -> Maybe a -> Text
        selectionName choices chosen = case chosen of
            Nothing -> say CommonAllSelection
            Just value -> maybe (say CommonAllSelection) snd (find ((== value) . fst) choices)
        base context header rows details empty =
            ManagementScreen {
                msTitle = say Title
                , msTabs = tabs
                , msContext = selectionLine : context
                , msHeader = header
                , msRows = rows
                , msDetails = details
                , msEmpty = empty
                , msMeters = []
                , msStacked = []
                , msSpark = Nothing
                , msBands = []
                , msNotes = []
                , msHelp = hintParts (keyHints (managementKeys lang))
                , msDetailTitle = say CommonDetailTitle
                }

        -- 定期取引 ------------------------------------------------------------
        recurringScreen = panelScreen (presentOccurrencePanel lang state today (managementOccurrences today state))

        -- 期首の取崩し --------------------------------------------------------
        reversalScreen = panelScreen (presentReversalPanel lang state today (managementReversals today state))

        panelScreen panel =
            (base [] (opHeader panel) (opRows panel) (opDetails panel) Nothing) {
                msContext = opContext panel
                , msEmpty = if null (opRows panel) then Just (opEmpty panel) else Nothing
                , msNotes = [opNote panel]
                }

        -- 予算予実 ------------------------------------------------------------
        budgetScreen =
            let
                report = budgetReport selection state
                rows = brRows report
                screen =
                    base
                        (budgetContext report)
                        ( map
                            say
                            [ BudgetColumnPeriod
                            , BudgetColumnAccount
                            , BudgetColumnDepartment
                            , BudgetColumnBudget
                            , BudgetColumnActual
                            , BudgetColumnVariance
                            , BudgetColumnAchievement
                            , BudgetColumnFavorability
                            ]
                        )
                        (map budgetRow rows)
                        (map budgetDetail rows)
                        ( if null rows
                            then Just (say BudgetEmpty)
                            else Nothing
                        )
            in
                screen {
                    msMeters =
                        [ ( say (BudgetMeterLabel (categoryName (bctType total)))
                          , achievement
                          , say $
                                BudgetMeterValue
                                    (percentText achievement)
                                    (groupDigits (bctActual total))
                                    (groupDigits (bctBudget total))
                          )
                        | total <- brTotals report
                        , Just achievement <- [bctAchievementRatio total]
                        ]
                    , msSpark = budgetSpark report
                    , msNotes =
                        say BudgetDefinition
                            : [ say $
                                    BudgetCategoryLine
                                        (categoryName (bctType total))
                                        (groupDigits (bctBudget total))
                                        (groupDigits (bctActual total))
                                        (signedDigits (bctVariance total))
                                        (maybe (say CommonNoValue) percentText (bctAchievementRatio total))
                              | total <- brTotals report
                              ]
                    }
        budgetContext report = case brView report of
            Nothing -> [say BudgetEmpty]
            Just view ->
                [ say $
                    BudgetContext
                        (bvvFiscalYear view)
                        (bvvEditionLabel view)
                        (bvvEditionIndex view + 1)
                        (bvvEditionCount view)
                ]
        budgetRow row =
            [ periodText (bcPeriod (bvrCell row))
            , bvrAccountCode row <> spaceSeparator <> bvrAccountName row
            , fromMaybe (say CommonUnassigned) (bvrDepartmentName row)
            , groupDigits (bvrBudget row)
            , groupDigits (bvrActual row)
            , signedDigits (bvrVariance row)
            , maybe (say CommonNoValue) percentText (bvrAchievementRatio row)
            , favorabilityText (bvrFavorability row)
            ]
        budgetDetail row =
            [ say $
                BudgetDetailAccount
                    (bvrAccountCode row)
                    (bvrAccountName row)
                    (categoryName (bvrAccountType row))
                    (sideName (bvrNormalSide row))
                    (fromMaybe (say CommonUnassigned) (bvrDepartmentName row))
            , say $
                BudgetDetailVariance
                    (maybe (say CommonNoValue) signedPercentText (bvrVarianceRatio row))
                    (maybe (say CommonNoValue) percentText (bvrAchievementRatio row))
                    (favorabilityText (bvrFavorability row))
            , say $
                BudgetDetailCumulative
                    (groupDigits (bvrCumulativeBudget row))
                    (groupDigits (bvrCumulativeActual row))
                    (signedDigits (bvrRemainingBudget row))
                    (groupDigits (bvrLandingForecast row))
            , say (BudgetDetailPriorYear (groupDigits (bvrPriorYearActual row)))
            ]
        budgetSpark report = case nonEmpty (brMonthly report) of
            Nothing -> Nothing
            Just monthly ->
                let
                    actuals = fmap (\(_, _, actual) -> actual) monthly
                    periodOf (period, _, _) = period
                in
                    Just
                        ( say BudgetSparkLabel
                        , map fromInteger (toList actuals)
                        , say $
                            BudgetSparkAxis
                                (periodText (periodOf (NE.head monthly)))
                                (periodText (periodOf (NE.last monthly)))
                                (groupDigits (minimum actuals))
                                (groupDigits (maximum actuals))
                        )

        -- 費用配賦 ------------------------------------------------------------
        allocationScreen =
            let
                reports = allocationReports today selection state
                flatRows =
                    [ (report, row)
                    | report <- reports
                    , row <- alrRows report
                    ]
                screen =
                    base
                        [ say $
                            AllocationContext
                                ( maybe
                                    (periodText (periodKeyOfDay today))
                                    periodText
                                    (selPeriod selection)
                                )
                        ]
                        ( map
                            say
                            [ AllocationColumnRule
                            , AllocationColumnTarget
                            , AllocationColumnBasis
                            , AllocationColumnAmount
                            , AllocationColumnShare
                            , AllocationColumnRemainder
                            ]
                        )
                        (map allocationRow flatRows)
                        (map allocationDetail flatRows)
                        ( if null flatRows
                            then Just (say AllocationEmpty)
                            else Nothing
                        )
            in
                screen {
                    msStacked =
                        [ ( say (AllocationStackedTitle (alrRuleName report))
                          , [ ( say $
                                    AllocationShareLabel
                                        (targetName row)
                                        (maybe (say CommonNoValue) percentText (alrShare row))
                                        (maybe (say CommonNoValue) groupDigits (alrAmount row))
                              , fromMaybe 0 (alrShare row)
                              )
                            | row <- alrRows report
                            ]
                          )
                        | report <- reports
                        , any (\row -> alrAmount row /= Nothing) (alrRows report)
                        ]
                    , msNotes = concatMap allocationNotes reports
                    }
        allocationRow (report, row) =
            [ alrRuleName report
            , targetName row
            , maybe (say CommonNoValue) rationalText (alrBasisValue row)
                <> spaceSeparator
                <> unitName (alrBasisUnit report)
            , maybe (say CommonNoValue) groupDigits (alrAmount row)
            , maybe (say CommonNoValue) percentText (alrShare row)
            , if alrRemainderBonus row == Just True
                then say AllocationRemainderYes
                else say CommonNoValue
            ]
        allocationDetail (report, row) =
            [ say $
                AllocationDetailBasis
                    (maybe (say CommonNoValue) rationalText (alrBasisValue row))
                    (unitName (alrBasisUnit report))
                    (basisSourceText report row)
                    (maybe (say CommonNoValue) (T.show) (alrBasisMeasuredOn row))
            , say $
                AllocationDetailExact
                    (maybe (say CommonNoValue) rationalText (alrExact row))
                    (maybe (say CommonNoValue) groupDigits (alrAmount row))
                    (maybe (say CommonNoValue) percentText (alrShare row))
            ]
        basisSourceText report row = case alrBasisSource row of
            Just source
                | not (T.null source) -> source
            _
                | AllocationBasisDerivedWarning `elem` alrWarnings report ->
                    say AllocationSourceDerived
                | otherwise -> say AllocationSourceUnknown
        allocationNotes report =
            say
                ( AllocationRuleLine
                    (alrRuleName report)
                    (T.show (alrVersionFrom report))
                    (alrVersionCount report)
                    (alrSourceAccountCode report <> spaceSeparator <> alrSourceAccountName report)
                    ( if T.null (alrSourceLabel report)
                        then say CommonUnassigned
                        else alrSourceLabel report
                    )
                    (groupDigits (alrSourceAmount report))
                    (basisName (alrBasisKind report))
                    (unitName (alrBasisUnit report))
                )
                : say
                    ( AllocationTotalLine
                        (maybe (say CommonNoValue) groupDigits (alrTotalAllocated report))
                        (groupDigits (alrSourceAmount report))
                        (balancedText (alrBalanced report))
                        ( if null (alrRemainderTargets report)
                            then say CommonNoValue
                            else T.intercalate japaneseListSeparator (alrRemainderTargets report)
                        )
                    )
                : map allocationWarningText (alrWarnings report)
        allocationWarningText = \case
            AllocationBasisMissingWarning targets ->
                say (AllocationWarnBasisMissing (T.intercalate japaneseListSeparator targets))
            AllocationSourceNotPositiveWarning amount ->
                say (AllocationWarnSourceNotPositive (groupDigits amount))
            AllocationRecordedWarning -> say AllocationWarnRecorded
            AllocationBasisDerivedWarning -> say AllocationWarnDerived
            AllocationVersionNotEffectiveWarning -> say AllocationWarnVersionNotEffective
        balancedText = \case
            Just True -> say AllocationBalancedYes
            Just False -> say AllocationBalancedNo
            Nothing -> say AllocationBalancedUnknown
        targetName row =
            if T.null (alrTargetLabel row)
                then say CommonUnassigned
                else alrTargetLabel row
        basisName = \case
            AreaBasis -> say AllocationBasisArea
            HeadcountBasis -> say AllocationBasisHeadcount
            SalesBasis -> say AllocationBasisSales
            WorkHoursBasis -> say AllocationBasisWorkHours
            CustomBasis customName -> say (AllocationBasisCustom customName)
        unitName = \case
            AreaUnit -> say AllocationUnitArea
            HeadcountUnit -> say AllocationUnitHeadcount
            YenUnit -> say AllocationUnitYen
            HourUnit -> say AllocationUnitHour
            CustomUnit customName -> customName

        -- 資金繰り予測 ----------------------------------------------------------
        forecastScreen =
            let
                report = forecastReport today selection state
                baselineOf date = lookup date (frBaseline report)
                screen =
                    base
                        [ say $
                            ForecastContext
                                (T.show (frOrigin report))
                                (frHorizonWeeks report)
                                (groupDigits (frOpeningCash report))
                        , say ForecastIntervalDefinition
                        ]
                        ( map
                            say
                            [ ForecastColumnDate
                            , ForecastColumnMedian
                            , ForecastColumnLower
                            , ForecastColumnUpper
                            , ForecastColumnBaseline
                            ]
                        )
                        [ [ T.show (fbrDate band)
                          , groupDigits (fbrMedian band)
                          , groupDigits (fbrLower band)
                          , groupDigits (fbrUpper band)
                          , maybe (say CommonNoValue) groupDigits (baselineOf (fbrDate band))
                          ]
                        | band <- frBands report
                        ]
                        [ [ say $
                                ForecastDetailRow
                                    (T.show (fbrDate band))
                                    (groupDigits (fbrMedian band))
                                    (groupDigits (fbrLower band))
                                    (groupDigits (fbrUpper band))
                                    (maybe (say CommonNoValue) groupDigits (baselineOf (fbrDate band)))
                          ]
                        | band <- frBands report
                        ]
                        ( if null (frBands report) && null (frBaseline report)
                            then Just (say ForecastEmpty)
                            else Nothing
                        )
                scaleLow =
                    minimum
                        ( 0
                            : [fromInteger (fbrLower band) | band <- frBands report]
                                <> [fromInteger amount | (_, amount) <- frActualCash report]
                                <> [fromInteger amount | (_, amount) <- frBaseline report]
                        )
                scaleHigh =
                    maximum
                        ( 0
                            : [fromInteger (fbrUpper band) | band <- frBands report]
                                <> [fromInteger amount | (_, amount) <- frActualCash report]
                                <> [fromInteger amount | (_, amount) <- frBaseline report]
                        )
                latestActual = fromInteger . snd . snd <$> unsnoc (frActualCash report)
            in
                screen {
                    msBands =
                        [ ( say (ForecastBandLabel (T.show (fbrDate band)))
                          , scaleLow
                          , scaleHigh
                          ,
                              ( fromInteger (fbrLower band)
                              , fromInteger (fbrMedian band)
                              , fromInteger (fbrUpper band)
                              )
                          , latestActual
                          )
                        | band <- frBands report
                        ]
                            <> [ ( say (ForecastBstsBandLabel (periodText period))
                                 , bstsScaleLow report
                                 , bstsScaleHigh report
                                 , (lower, median, upper)
                                 , lookup period (frBstsActual report)
                                 )
                               | (period, lower, median, upper) <- frBstsBands report
                               ]
                    , msSpark = forecastSpark report
                    , msNotes = forecastNotes report scaleLow scaleHigh
                    }
        forecastSpark report =
            let
                points =
                    frActualCash report
                        <> [ (fbrDate band, fbrMedian band)
                           | band <- frBands report
                           ]
            in
                case nonEmpty points of
                    Nothing -> Nothing
                    Just spark ->
                        let
                            amounts = fmap snd spark
                        in
                            Just
                                ( say ForecastSparkLabel
                                , map fromInteger (toList amounts)
                                , say $
                                    ForecastSparkAxis
                                        (T.show (fst (NE.head spark)))
                                        (T.show (fst (NE.last spark)))
                                        (groupDigits (minimum amounts))
                                        (groupDigits (maximum amounts))
                                )
        forecastNotes report scaleLow scaleHigh =
            [ say $
                ForecastCollectionsLine
                    (groupDigits (frExpectedCollections report))
                    (frOpenItemCount report)
                    (groupDigits (frReceivableTotal report))
                    (groupDigits (frPayableTotal report))
            ]
                <> [say ForecastProbabilisticNo | not (frProbabilistic report)]
                <> [ say $
                        ForecastShortfallLine
                            (groupDigits (frFloor report))
                            (percentText (toRational probability))
                   | Just probability <- [frShortfallProbability report]
                   ]
                <> [ say $
                        ForecastScaleLine
                            (groupDigits (round scaleLow))
                            (groupDigits (round scaleHigh))
                   | not (null (frBands report))
                   ]
                <> [say ForecastModelTitle]
                <> concatMap modelNotes (frModels report)
                <> counterpartyNotes report
                <> [say ForecastBstsTitle | not (null (frBstsBands report))]
                <> map forecastWarningText (frWarnings report)
                <> detailNotes report
        modelNotes model =
            [ say $
                ForecastModelLine
                    (modelName (mrKind model))
                    (maybe (say CommonNoValue) T.show (mrTrainingFrom model))
                    (maybe (say CommonNoValue) T.show (mrTrainingTo model))
                    (mrTrainingCount model)
            , case (mrBacktestMae model, mrBaselineMae model) of
                (Just maeValue, Just baselineValue) ->
                    say $
                        ForecastBacktestLine
                            (groupDigits (round maeValue))
                            (groupDigits (round baselineValue))
                            ( maybe
                                (say CommonNoValue)
                                (percentText . toRational)
                                (mrCoverage model)
                            )
                _ -> say ForecastBacktestNone
            , case mrAdoptable model of
                Just True -> say ForecastAdoptableYes
                Just False -> say ForecastAdoptableNo
                Nothing -> say ForecastAdoptableUnknown
            , assumptionText (mrKind model)
            ]
                <> map forecastWarningText (mrWarnings model)
        modelName = \case
            SurvivalModel -> say ForecastModelSurvival
            HierarchicalModel -> say ForecastModelHierarchical
            BstsModel -> say ForecastModelBsts
        assumptionText = \case
            SurvivalModel -> say ForecastAssumptionSurvival
            HierarchicalModel -> say ForecastAssumptionHierarchical
            BstsModel -> say ForecastAssumptionBsts
        counterpartyNotes report
            | null (frCounterpartyEffects report) = []
            | otherwise =
                say ForecastCounterpartyTitle
                    : [ say $
                            ForecastCounterpartyLine
                                (ceName effect)
                                (decimalText (ceExpectedDays effect))
                                (percentText (toRational (ceDelayProbability effect)))
                                (maybe (say CommonNoValue) decimalText (ceObservedDays effect))
                                (ceCount effect)
                      | effect <- frCounterpartyEffects report
                      ]
        forecastWarningText = \case
            InsufficientSettledWarning count -> say (ForecastWarnInsufficient count)
            SparseCounterpartyWarning counterparty count ->
                say (ForecastWarnSparse counterparty count)
            ModelFitFailedWarning -> say ForecastWarnFitFailed
            ScheduledFlowsExcludedWarning -> say ForecastWarnScheduledExcluded
            HierarchicalReferenceOnlyWarning -> say ForecastWarnHierarchicalReference
            BstsInsufficientWarning count -> say (ForecastWarnBstsInsufficient count)
            NoOpenItemsWarning -> say ForecastWarnNoOpenItems
        detailNotes report
            | null (frDetail report) = []
            | otherwise =
                say ForecastDetailTitle
                    : [detailText kind value | (kind, value) <- frDetail report]
        detailText kind value = case kind of
            SigmaDetail -> say (ForecastDetailSigma (decimalText value))
            DrawsDetail -> say (ForecastDetailDraws (groupDigits (round value)))
            RunsDetail -> say (ForecastDetailRuns (groupDigits (round value)))
            LogLikelihoodDetail -> say (ForecastDetailLogLikelihood (decimalText value))
        bstsScaleLow report =
            minimum
                ( 0
                    : [lower | (_, lower, _, _) <- frBstsBands report]
                        <> [amount | (_, amount) <- frBstsActual report]
                )
        bstsScaleHigh report =
            maximum
                ( 0
                    : [upper | (_, _, _, upper) <- frBstsBands report]
                        <> [amount | (_, amount) <- frBstsActual report]
                )

        -- 共通の整形 ------------------------------------------------------------
        periodText period =
            say $
                CommonPeriod
                    (T.show (periodKeyYear period))
                    (T.show (periodKeyMonth period))
        categoryName = \case
            Just Asset -> say CommonCategoryAsset
            Just Liability -> say CommonCategoryLiability
            Just Equity -> say CommonCategoryEquity
            Just Income -> say CommonCategoryIncome
            Just Expense -> say CommonCategoryExpense
            Nothing -> say CommonCategoryUnknown
        sideName = \case
            Debit -> say CommonSideDebit
            Credit -> say CommonSideCredit
        favorabilityText = \case
            FavorableVariance -> say BudgetFavorable
            UnfavorableVariance -> say BudgetUnfavorable
            OnBudgetVariance -> say BudgetOnBudget
            NeutralVariance -> say BudgetNeutral


signedDigits :: Integer -> Text
signedDigits amount
    | amount > 0 = plusSign <> groupDigits amount
    | otherwise = groupDigits amount


-- | 比率を小数1桁の%にする（例：120.0%）。
percentText :: Rational -> Text
percentText ratio =
    decimalText (fromRational (ratio * 100)) <> percentSign


signedPercentText :: Rational -> Text
signedPercentText ratio
    | ratio > 0 = plusSign <> percentText ratio
    | otherwise = percentText ratio


decimalText :: Double -> Text
decimalText value =
    let
        scaled = round (value * 10) :: Integer
        sign = if scaled < 0 then minusSign else mempty
        absolute = abs scaled
    in
        sign
            <> groupDigits (absolute `div` 10)
            <> decimalPoint
            <> T.show (absolute `mod` 10)


-- | 有理数を整数なら桁区切り、そうでなければ小数1桁で示す。
rationalText :: Rational -> Text
rationalText value
    | denominator' == 1 = groupDigits numerator'
    | otherwise = decimalText (fromRational value)
    where
        numerator' = numerator value
        denominator' = denominator value
