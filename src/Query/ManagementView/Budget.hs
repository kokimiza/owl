-- | 予算予実：選んだ予算と、絞り込んだ行・集計・推移
module Query.ManagementView.Budget
    ( BudgetReport (..)
    , selectedBudget
    , budgetReport
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sortOn, unsnoc)

import Domain.Book (BookState, bookManagement)
import Domain.Book.Account (AccountType (..))
import Domain.Management (Budget, BudgetCellKey (..), budgetFiscalYear, budgetId, findAllBudgets)
import Domain.Management.Tags (PeriodKey)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Query.BudgetVarianceView
    ( BudgetCategoryTotal
    , BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    , budgetVarianceView
    , categoryTotals
    )
import Query.ManagementView.Selection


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
