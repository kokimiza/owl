-- | 予算と実績のタブ（設計書 6.24.5）。
module Interface.Presenter.Management.Budget.Variance
    ( budgetScreen
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import Data.List.NonEmpty qualified as NE

import Domain.Management (BudgetCellKey (..))
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Catalog.Token (spaceSeparator)
import Interface.Presenter.Management.Budget.Format
import Interface.Presenter.Management.Budget.Screen
import Query.BudgetVarianceView
    ( BudgetCategoryTotal (..)
    , BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    )
import Query.ManagementView


budgetScreen :: Language -> ManagementScreen -> BudgetReport -> ManagementScreen
budgetScreen lang screen report =
    let
        rows = brRows report
        page =
            filled
                screen
                (budgetContext lang report)
                ( map
                    (managementText lang)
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
                (map (budgetRow lang) rows)
                (map (budgetDetail lang) rows)
                ( if null rows
                    then Just (managementText lang BudgetEmpty)
                    else Nothing
                )
    in
        page {
            msMeters =
                [ ( managementText lang (BudgetMeterLabel (categoryName lang (bctType total)))
                  , achievement
                  , managementText lang $
                        BudgetMeterValue
                            (percentText achievement)
                            (groupDigits (bctActual total))
                            (groupDigits (bctBudget total))
                  )
                | total <- brTotals report
                , Just achievement <- [bctAchievementRatio total]
                ]
            , msSpark = budgetSpark lang report
            , msNotes =
                managementText lang BudgetDefinition
                    : [ managementText lang $
                            BudgetCategoryLine
                                (categoryName lang (bctType total))
                                (groupDigits (bctBudget total))
                                (groupDigits (bctActual total))
                                (signedDigits (bctVariance total))
                                (maybe (managementText lang CommonNoValue) percentText (bctAchievementRatio total))
                      | total <- brTotals report
                      ]
            }


budgetContext :: Language -> BudgetReport -> [Text]
budgetContext lang report = case brView report of
    Nothing -> [managementText lang BudgetEmpty]
    Just view ->
        [ managementText lang $
            BudgetContext
                (bvvFiscalYear view)
                (bvvEditionLabel view)
                (bvvEditionIndex view + 1)
                (bvvEditionCount view)
        ]


budgetRow :: Language -> BudgetVarianceRow -> [Text]
budgetRow lang row =
    [ periodText lang (bcPeriod (bvrCell row))
    , bvrAccountCode row <> spaceSeparator <> bvrAccountName row
    , fromMaybe (managementText lang CommonUnassigned) (bvrDepartmentName row)
    , groupDigits (bvrBudget row)
    , groupDigits (bvrActual row)
    , signedDigits (bvrVariance row)
    , maybe (managementText lang CommonNoValue) percentText (bvrAchievementRatio row)
    , favorabilityText lang (bvrFavorability row)
    ]


budgetDetail :: Language -> BudgetVarianceRow -> [Text]
budgetDetail lang row =
    [ managementText lang $
        BudgetDetailAccount
            (bvrAccountCode row)
            (bvrAccountName row)
            (categoryName lang (bvrAccountType row))
            (sideName lang (bvrNormalSide row))
            (fromMaybe (managementText lang CommonUnassigned) (bvrDepartmentName row))
    , managementText lang $
        BudgetDetailVariance
            (maybe (managementText lang CommonNoValue) signedPercentText (bvrVarianceRatio row))
            (maybe (managementText lang CommonNoValue) percentText (bvrAchievementRatio row))
            (favorabilityText lang (bvrFavorability row))
    , managementText lang $
        BudgetDetailCumulative
            (groupDigits (bvrCumulativeBudget row))
            (groupDigits (bvrCumulativeActual row))
            (signedDigits (bvrRemainingBudget row))
            (groupDigits (bvrLandingForecast row))
    , managementText lang (BudgetDetailPriorYear (groupDigits (bvrPriorYearActual row)))
    ]


budgetSpark :: Language -> BudgetReport -> Maybe (Text, [Double], Text)
budgetSpark lang report = case nonEmpty (brMonthly report) of
    Nothing -> Nothing
    Just monthly ->
        let
            actuals = fmap (\(_, _, actual) -> actual) monthly
            periodOf (period, _, _) = period
        in
            Just
                ( managementText lang BudgetSparkLabel
                , map fromInteger (toList actuals)
                , managementText lang $
                    BudgetSparkAxis
                        (periodText lang (periodOf (NE.head monthly)))
                        (periodText lang (periodOf (NE.last monthly)))
                        (groupDigits (minimum actuals))
                        (groupDigits (maximum actuals))
                )
