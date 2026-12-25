-- | 予算の版と実績を突き合わせ、累計・残予算・着地見込みを導出する（設計書 6.24.5）。
module Query.BudgetVarianceView.Projection
    ( budgetVarianceView
    , addCumulative
    , categoryTotals
    )
where

import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookManagement, bookOffices)
import Domain.Book.Account (Side (..), accountType, code, deriveNormalSide, findAccount, name)
import Domain.Management
    ( BudgetCellKey (..)
    , BudgetEdition (..)
    , budgetEditions
    , budgetFiscalYear
    , departmentContent
    , departmentName
    , findBudget
    , findDepartment
    )
import Domain.Management.Tags
    ( BudgetId
    , LineTags (..)
    , mkPeriodKey
    , periodKeyMonth
    , periodKeyYear
    , withoutTax
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Money (minor)
import Query.BudgetVarianceView.Actual
import Query.BudgetVarianceView.Row


{- | 予算予実。版は 'Nothing' なら最新の版、'Just' n なら n 番目（0始まり）。
範囲外の版・存在しない予算は 'Nothing'。
-}
budgetVarianceView
    :: BookState
    -> BudgetId
    -> Maybe Int
    -> Bool
    -> Maybe BudgetVarianceView
budgetVarianceView state budgetId editionIndex includeDrafts = do
    budget <- findBudget budgetId management
    (index, edition) <- pickEdition budget editionIndex
    let
        actuals = actualByCell state includeDrafts
        budgetCells = Map.mapKeys stripCellTax (beCells edition)
        -- 予算にないセルの実績は、予算の対象期間の範囲内だけ行にする
        -- （前年同月などの範囲外実績は前年同月欄の材料としてだけ使う）
        budgetPeriods = map bcPeriod (Map.keys budgetCells)
        inBudgetRange cell = case budgetPeriods of
            [] -> True
            periods ->
                minimum periods <= bcPeriod cell
                    && bcPeriod cell <= maximum periods
        cells =
            Map.keys budgetCells
                <> [ c
                   | c <- Map.keys actuals
                   , Map.notMember c budgetCells
                   , inBudgetRange c
                   ]
        baseRows = [baseRow budgetCells actuals cell | cell <- cells]
        rows = sortOn rowOrder (addCumulative actuals baseRows)
    pure
        BudgetVarianceView {
            bvvBudget = budgetId
            , bvvFiscalYear = fiscalYearText (budgetFiscalYear budget)
            , bvvEditionLabel = beLabel edition
            , bvvEditionIndex = index
            , bvvEditionCount = length (editionList budget)
            , bvvIncludesDrafts = includeDrafts
            , bvvRows = rows
            , bvvCategoryTotals = categoryTotals rows
            }
    where
        management = bookManagement state
        editionList budget = case budgetEditions budget of
            e :| es -> e : es
        pickEdition budget = \case
            Nothing ->
                Just (length (budgetEditions budget) - 1, NE.last (budgetEditions budget))
            Just n
                | n < 0 -> Nothing
                | otherwise -> case drop n (editionList budget) of
                    e : _ -> Just (n, e)
                    [] -> Nothing
        fiscalYearText (FiscalYearId text) = text
        stripCellTax cell = cell {bcTags = withoutTax (bcTags cell)}
        rowOrder row =
            ( bcPeriod (bvrCell row)
            , bvrAccountCode row
            , bvrDepartmentName row
            )
        baseRow budgetCells actuals cell =
            let
                account = findAccount (bcAccount cell) (bookChart state)
                budgetAmount = maybe 0 minor (Map.lookup cell budgetCells)
                actualAmount = Map.findWithDefault 0 cell actuals
                variance = actualAmount - budgetAmount
                type' = accountType <$> account
                tags = bcTags cell
            in
                BudgetVarianceRow {
                    bvrCell = cell
                    , bvrAccountCode = maybe mempty code account
                    , bvrAccountName = maybe mempty name account
                    , bvrAccountType = type'
                    , bvrNormalSide = maybe Debit deriveNormalSide account
                    , bvrDepartmentId = tagDepartment tags
                    , bvrDepartmentName =
                        departmentName . departmentContent
                            <$> (tagDepartment tags >>= flip findDepartment management)
                    , bvrOfficeName =
                        officeName . officeContent
                            <$> (tagOffice tags >>= flip findOffice (bookOffices state))
                    , bvrDimensionLabels = dimensionLabels state tags
                    , bvrBudget = budgetAmount
                    , bvrActual = actualAmount
                    , bvrVariance = variance
                    , bvrVarianceRatio = ratioOf variance budgetAmount
                    , bvrAchievementRatio = ratioOf actualAmount budgetAmount
                    , bvrFavorability = favorabilityOf type' variance
                    , bvrCumulativeBudget = 0
                    , bvrCumulativeActual = 0
                    , bvrRemainingBudget = 0
                    , bvrLandingForecast = 0
                    , bvrPriorYearActual =
                        Map.findWithDefault
                            0
                            cell {bcPeriod = priorYear (bcPeriod cell)}
                            actuals
                    }
        ratioOf numerator denominator
            | denominator == 0 = Nothing
            | otherwise =
                Just (fromInteger numerator / fromInteger denominator)
        priorYear period =
            maybe period id $
                mkPeriodKey (periodKeyYear period - 1) (periodKeyMonth period)


-- | 同じ科目・割当の中で期間順に累計し、残予算と着地見込みを埋める。
addCumulative
    :: Map BudgetCellKey Integer -> [BudgetVarianceRow] -> [BudgetVarianceRow]
addCumulative _ rows = concatMap fillGroup (Map.elems grouped)
    where
        grouped =
            Map.fromListWith
                (<>)
                [ ((bcAccount (bvrCell row), bcTags (bvrCell row)), [row])
                | row <- rows
                ]
        fillGroup group =
            let
                ordered = sortOn (bcPeriod . bvrCell) group
                totalBudget = sum (map bvrBudget ordered)
                cumulative =
                    scanl1
                        ( \(budgetSum, actualSum) (budget', actual') ->
                            (budgetSum + budget', actualSum + actual')
                        )
                        [(bvrBudget row, bvrActual row) | row <- ordered]
            in
                [ row {
                    bvrCumulativeBudget = cumulativeBudget
                    , bvrCumulativeActual = cumulativeActual
                    , bvrRemainingBudget = totalBudget - cumulativeActual
                    , bvrLandingForecast =
                        cumulativeActual + (totalBudget - cumulativeBudget)
                    }
                | (row, (cumulativeBudget, cumulativeActual)) <-
                    zip ordered cumulative
                ]


categoryTotals :: [BudgetVarianceRow] -> [BudgetCategoryTotal]
categoryTotals rows =
    [ BudgetCategoryTotal {
        bctType = type'
        , bctBudget = budgetSum
        , bctActual = actualSum
        , bctVariance = actualSum - budgetSum
        , bctAchievementRatio =
            if budgetSum == 0
                then Nothing
                else Just (fromInteger actualSum / fromInteger budgetSum)
        }
    | (type', group) <- Map.toList grouped
    , let
        budgetSum = sum (map bvrBudget group)
        actualSum = sum (map bvrActual group)
    ]
    where
        grouped =
            Map.fromListWith
                (<>)
                [(bvrAccountType row, [row]) | row <- rows]
