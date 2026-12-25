{-# LANGUAGE TemplateHaskell #-}

{- | 文言：管理会計画面（設計書 6.24.5〜6.24.7）。
文言の正本は @messages/management/budget/@ の JSON 定義。
-}
module Interface.Catalog.Management.Budget
    ( ManagementText (..)
    , managementText
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Haraglide.TH
    ( defaultSettings
    , haraglideDispatcher
    , settingsBaseLocale
    , settingsDirectory
    )

import Interface.Catalog.Language (Language, localeOf)
import Query.Forecast (DueBasis (..), EstimateScope (..), SettlementSegment (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/budget"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data ManagementText
    = Title
    | TabBudget
    | TabAllocation
    | TabForecast
    | TabRecurring
    | TabReversal
    | CommonNoValue
    | CommonUnassigned
    | CommonAllSelection
    | CommonDetailTitle
    | CommonSelection Text Text Text
    | CommonPeriod Text Text
    | CommonCategoryAsset
    | CommonCategoryLiability
    | CommonCategoryEquity
    | CommonCategoryIncome
    | CommonCategoryExpense
    | CommonCategoryUnknown
    | CommonSideDebit
    | CommonSideCredit
    | BudgetContext Text Text Int Int
    | BudgetDefinition
    | BudgetEmpty
    | BudgetColumnPeriod
    | BudgetColumnAccount
    | BudgetColumnDepartment
    | BudgetColumnBudget
    | BudgetColumnActual
    | BudgetColumnVariance
    | BudgetColumnAchievement
    | BudgetColumnFavorability
    | BudgetFavorable
    | BudgetUnfavorable
    | BudgetOnBudget
    | BudgetNeutral
    | BudgetCategoryLine Text Text Text Text Text
    | BudgetMeterLabel Text
    | BudgetMeterValue Text Text Text
    | BudgetSparkLabel
    | BudgetSparkAxis Text Text Text Text
    | BudgetDetailAccount Text Text Text Text Text
    | BudgetDetailVariance Text Text Text
    | BudgetDetailCumulative Text Text Text Text
    | BudgetDetailPriorYear Text
    | AllocationContext Text
    | AllocationEmpty
    | AllocationRuleLine Text Text Int Text Text Text Text Text
    | AllocationColumnRule
    | AllocationColumnTarget
    | AllocationColumnBasis
    | AllocationColumnAmount
    | AllocationColumnShare
    | AllocationColumnRemainder
    | AllocationRemainderYes
    | AllocationTotalLine Text Text Text Text
    | AllocationBalancedYes
    | AllocationBalancedNo
    | AllocationBalancedUnknown
    | AllocationStackedTitle Text
    | AllocationShareLabel Text Text Text
    | AllocationBasisArea
    | AllocationBasisHeadcount
    | AllocationBasisSales
    | AllocationBasisWorkHours
    | AllocationBasisCustom Text
    | AllocationUnitArea
    | AllocationUnitHeadcount
    | AllocationUnitYen
    | AllocationUnitHour
    | AllocationDetailBasis Text Text Text Text
    | AllocationDetailExact Text Text Text
    | AllocationSourceDerived
    | AllocationSourceUnknown
    | AllocationWarnBasisMissing Text
    | AllocationWarnSourceNotPositive Text
    | AllocationWarnRecorded
    | AllocationWarnDerived
    | AllocationWarnVersionNotEffective
    | ForecastContext Text Int Text
    | ForecastIntervalDefinition
    | ForecastEmpty
    | ForecastColumnDate
    | ForecastColumnMedian
    | ForecastColumnLower
    | ForecastColumnUpper
    | ForecastColumnBaseline
    | ForecastBandLabel Text
    | ForecastScaleLine Text Text
    | ForecastSparkLabel
    | ForecastSparkAxis Text Text Text Text
    | ForecastCollectionsLine Text Int Text Text
    | ForecastShortfallLine Text Text
    | ForecastProbabilisticNo
    | ForecastModelTitle
    | ForecastModelSurvival
    | ForecastModelHierarchical
    | ForecastModelBsts
    | ForecastModelLine Text Text Text Int
    | ForecastBacktestLine Text Text Text
    | ForecastBacktestNone
    | ForecastAdoptableYes
    | ForecastAdoptableNo
    | ForecastAdoptableUnknown
    | ForecastAssumptionSurvival
    | ForecastAssumptionHierarchical
    | ForecastAssumptionBsts
    | ForecastCounterpartyTitle
    | ForecastCounterpartyLine Text Text Text Text Int
    | ForecastBstsTitle
    | ForecastBstsBandLabel Text
    | ForecastWarnInsufficient Int
    | ForecastWarnSparse Text Int
    | ForecastWarnSparseSegment SettlementSegment Int
    | ForecastWarnFitFailed
    | ForecastWarnScheduledExcluded
    | ForecastPlannedTitle
    | ForecastEstimateTitle
    | ForecastEstimateLine (Maybe Text) SettlementSegment Int Text EstimateScope Int
    | ForecastCovariatesUsed
    | ForecastAssumedDue DueBasis Int Text
    | ForecastFutureOrigin Text
    | ForecastCounterpartyNone
    | ForecastConditionLine Text Text Text
    | ForecastPlannedLine Text Int Text
    | ForecastWarnPastPlanned Text Int
    | ForecastWarnAmountUndecided Text Int
    | ForecastWarnUnlinkedPayment Text
    | ForecastWarnScheduleUnavailable Text
    | ForecastWarnOtherCurrency Text
    | ForecastWarnHierarchicalReference
    | ForecastWarnBstsInsufficient Int
    | ForecastWarnNoOpenItems
    | ForecastDetailTitle
    | ForecastDetailSigma Text
    | ForecastDetailDraws Text
    | ForecastDetailRuns Text
    | ForecastDetailLogLikelihood Text
    | ForecastDetailRow Text Text Text Text Text
    deriving stock (Eq, Show)


managementText :: Language -> ManagementText -> Text
managementText lang = \case
    Title -> title locale
    TabBudget -> tabBudget locale
    TabAllocation -> tabAllocation locale
    TabForecast -> tabForecast locale
    TabRecurring -> tabRecurring locale
    TabReversal -> tabReversal locale
    CommonNoValue -> commonNoValue locale
    CommonUnassigned -> commonUnassigned locale
    CommonAllSelection -> commonAllSelection locale
    CommonDetailTitle -> commonDetailTitle locale
    CommonSelection v0 v1 v2 -> commonSelection locale v1 v2 v0
    CommonPeriod v0 v1 -> commonPeriod locale v1 v0
    CommonCategoryAsset -> commonCategoryAsset locale
    CommonCategoryLiability -> commonCategoryLiability locale
    CommonCategoryEquity -> commonCategoryEquity locale
    CommonCategoryIncome -> commonCategoryIncome locale
    CommonCategoryExpense -> commonCategoryExpense locale
    CommonCategoryUnknown -> commonCategoryUnknown locale
    CommonSideDebit -> commonSideDebit locale
    CommonSideCredit -> commonSideCredit locale
    BudgetContext v0 v1 v2 v3 -> budgetContext locale v1 v3 v2 v0
    BudgetDefinition -> budgetDefinition locale
    BudgetEmpty -> budgetEmpty locale
    BudgetColumnPeriod -> budgetColumnPeriod locale
    BudgetColumnAccount -> budgetColumnAccount locale
    BudgetColumnDepartment -> budgetColumnDepartment locale
    BudgetColumnBudget -> budgetColumnBudget locale
    BudgetColumnActual -> budgetColumnActual locale
    BudgetColumnVariance -> budgetColumnVariance locale
    BudgetColumnAchievement -> budgetColumnAchievement locale
    BudgetColumnFavorability -> budgetColumnFavorability locale
    BudgetFavorable -> budgetFavorable locale
    BudgetUnfavorable -> budgetUnfavorable locale
    BudgetOnBudget -> budgetOnBudget locale
    BudgetNeutral -> budgetNeutral locale
    BudgetCategoryLine v0 v1 v2 v3 v4 -> budgetCategoryLine locale v4 v2 v1 v0 v3
    BudgetMeterLabel v0 -> budgetMeterLabel locale v0
    BudgetMeterValue v0 v1 v2 -> budgetMeterValue locale v0 v1 v2
    BudgetSparkLabel -> budgetSparkLabel locale
    BudgetSparkAxis v0 v1 v2 v3 -> budgetSparkAxis locale v0 v3 v2 v1
    BudgetDetailAccount v0 v1 v2 v3 v4 -> budgetDetailAccount locale v2 v0 v4 v1 v3
    BudgetDetailVariance v0 v1 v2 -> budgetDetailVariance locale v1 v2 v0
    BudgetDetailCumulative v0 v1 v2 v3 -> budgetDetailCumulative locale v1 v0 v3 v2
    BudgetDetailPriorYear v0 -> budgetDetailPriorYear locale v0
    AllocationContext v0 -> allocationContext locale v0
    AllocationEmpty -> allocationEmpty locale
    AllocationRuleLine v0 v1 v2 v3 v4 v5 v6 v7 -> allocationRuleLine locale v6 v0 v3 v5 v4 v7 v2 v1
    AllocationColumnRule -> allocationColumnRule locale
    AllocationColumnTarget -> allocationColumnTarget locale
    AllocationColumnBasis -> allocationColumnBasis locale
    AllocationColumnAmount -> allocationColumnAmount locale
    AllocationColumnShare -> allocationColumnShare locale
    AllocationColumnRemainder -> allocationColumnRemainder locale
    AllocationRemainderYes -> allocationRemainderYes locale
    AllocationTotalLine v0 v1 v2 v3 -> allocationTotalLine locale v2 v3 v1 v0
    AllocationBalancedYes -> allocationBalancedYes locale
    AllocationBalancedNo -> allocationBalancedNo locale
    AllocationBalancedUnknown -> allocationBalancedUnknown locale
    AllocationStackedTitle v0 -> allocationStackedTitle locale v0
    AllocationShareLabel v0 v1 v2 -> allocationShareLabel locale v2 v1 v0
    AllocationBasisArea -> allocationBasisArea locale
    AllocationBasisHeadcount -> allocationBasisHeadcount locale
    AllocationBasisSales -> allocationBasisSales locale
    AllocationBasisWorkHours -> allocationBasisWorkHours locale
    AllocationBasisCustom v0 -> allocationBasisCustom locale v0
    AllocationUnitArea -> allocationUnitArea locale
    AllocationUnitHeadcount -> allocationUnitHeadcount locale
    AllocationUnitYen -> allocationUnitYen locale
    AllocationUnitHour -> allocationUnitHour locale
    AllocationDetailBasis v0 v1 v2 v3 -> allocationDetailBasis locale v3 v2 v1 v0
    AllocationDetailExact v0 v1 v2 -> allocationDetailExact locale v1 v0 v2
    AllocationSourceDerived -> allocationSourceDerived locale
    AllocationSourceUnknown -> allocationSourceUnknown locale
    AllocationWarnBasisMissing v0 -> allocationWarnBasisMissing locale v0
    AllocationWarnSourceNotPositive v0 -> allocationWarnSourceNotPositive locale v0
    AllocationWarnRecorded -> allocationWarnRecorded locale
    AllocationWarnDerived -> allocationWarnDerived locale
    AllocationWarnVersionNotEffective -> allocationWarnVersionNotEffective locale
    ForecastContext v0 v1 v2 -> forecastContext locale v1 v2 v0
    ForecastIntervalDefinition -> forecastIntervalDefinition locale
    ForecastEmpty -> forecastEmpty locale
    ForecastColumnDate -> forecastColumnDate locale
    ForecastColumnMedian -> forecastColumnMedian locale
    ForecastColumnLower -> forecastColumnLower locale
    ForecastColumnUpper -> forecastColumnUpper locale
    ForecastColumnBaseline -> forecastColumnBaseline locale
    ForecastBandLabel v0 -> forecastBandLabel locale v0
    ForecastScaleLine v0 v1 -> forecastScaleLine locale v1 v0
    ForecastSparkLabel -> forecastSparkLabel locale
    ForecastSparkAxis v0 v1 v2 v3 -> forecastSparkAxis locale v0 v3 v2 v1
    ForecastCollectionsLine v0 v1 v2 v3 -> forecastCollectionsLine locale v1 v0 v3 v2
    ForecastShortfallLine v0 v1 -> forecastShortfallLine locale v0 v1
    ForecastProbabilisticNo -> forecastProbabilisticNo locale
    ForecastModelTitle -> forecastModelTitle locale
    ForecastModelSurvival -> forecastModelSurvival locale
    ForecastModelHierarchical -> forecastModelHierarchical locale
    ForecastModelBsts -> forecastModelBsts locale
    ForecastModelLine v0 v1 v2 v3 -> forecastModelLine locale v3 v1 v0 v2
    ForecastBacktestLine v0 v1 v2 -> forecastBacktestLine locale v1 v2 v0
    ForecastBacktestNone -> forecastBacktestNone locale
    ForecastAdoptableYes -> forecastAdoptableYes locale
    ForecastAdoptableNo -> forecastAdoptableNo locale
    ForecastAdoptableUnknown -> forecastAdoptableUnknown locale
    ForecastAssumptionSurvival -> forecastAssumptionSurvival locale
    ForecastAssumptionHierarchical -> forecastAssumptionHierarchical locale
    ForecastAssumptionBsts -> forecastAssumptionBsts locale
    ForecastCounterpartyTitle -> forecastCounterpartyTitle locale
    ForecastCounterpartyLine v0 v1 v2 v3 v4 -> forecastCounterpartyLine locale v4 v1 v2 v0 v3
    ForecastBstsTitle -> forecastBstsTitle locale
    ForecastBstsBandLabel v0 -> forecastBstsBandLabel locale v0
    ForecastWarnInsufficient v0 -> forecastWarnInsufficient locale v0
    ForecastWarnSparse v0 v1 -> forecastWarnSparse locale v1 v0
    ForecastWarnSparseSegment segment count ->
        forecastWarnSparseSegment locale count (segmentText lang segment)
    ForecastWarnFitFailed -> forecastWarnFitFailed locale
    ForecastWarnScheduledExcluded -> forecastWarnScheduledExcluded locale
    ForecastEstimateTitle -> forecastEstimateTitle locale
    ForecastEstimateLine who segment count total scope settled ->
        forecastEstimateLine
            locale
            (scopeText lang scope)
            count
            (segmentText lang segment)
            settled
            total
            (fromMaybe (forecastEstimateAnyone locale) who)
    ForecastCovariatesUsed -> forecastCovariatesUsed locale
    ForecastAssumedDue basis count total -> case basis of
        DueRecorded -> mempty
        DueByCounterparty -> forecastAssumedByCounterparty locale count total
        DueBySegment -> forecastAssumedBySegment locale count total
        DueByDefault -> forecastAssumedByDefault locale count total
    ForecastPlannedTitle -> forecastPlannedTitle locale
    ForecastFutureOrigin v0 -> forecastFutureOrigin locale v0
    ForecastCounterpartyNone -> forecastCounterpartyNone locale
    ForecastConditionLine v0 v1 v2 -> forecastConditionLine locale v0 v1 v2
    ForecastPlannedLine v0 v1 v2 -> forecastPlannedLine locale v1 v0 v2
    ForecastWarnPastPlanned v0 v1 -> forecastWarnPastPlanned locale v1 v0
    ForecastWarnAmountUndecided v0 v1 -> forecastWarnAmountUndecided locale v1 v0
    ForecastWarnUnlinkedPayment v0 -> forecastWarnUnlinkedPayment locale v0
    ForecastWarnScheduleUnavailable v0 -> forecastWarnScheduleUnavailable locale v0
    ForecastWarnOtherCurrency v0 -> forecastWarnOtherCurrency locale v0
    ForecastWarnHierarchicalReference -> forecastWarnHierarchicalReference locale
    ForecastWarnBstsInsufficient v0 -> forecastWarnBstsInsufficient locale v0
    ForecastWarnNoOpenItems -> forecastWarnNoOpenItems locale
    ForecastDetailTitle -> forecastDetailTitle locale
    ForecastDetailSigma v0 -> forecastDetailSigma locale v0
    ForecastDetailDraws v0 -> forecastDetailDraws locale v0
    ForecastDetailRuns v0 -> forecastDetailRuns locale v0
    ForecastDetailLogLikelihood v0 -> forecastDetailLogLikelihood locale v0
    ForecastDetailRow v0 v1 v2 v3 v4 -> forecastDetailRow locale v4 v0 v2 v1 v3
    where
        locale = localeOf lang


segmentText :: Language -> SettlementSegment -> Text
segmentText lang = \case
    FromCustomers -> forecastSegmentFromCustomers (localeOf lang)
    ToSuppliers -> forecastSegmentToSuppliers (localeOf lang)
    FromOthers -> forecastSegmentFromOthers (localeOf lang)
    ToOthers -> forecastSegmentToOthers (localeOf lang)


scopeText :: Language -> EstimateScope -> Text
scopeText lang = \case
    OwnHistory -> forecastScopeOwn (localeOf lang)
    SegmentHistory -> forecastScopeSegment (localeOf lang)
    WholeHistory -> forecastScopeWhole (localeOf lang)
