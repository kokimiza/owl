-- | 予算と、その版（設計書 6.24.5）。
module Domain.Management.Budget
    ( Budget
    , budgetId
    , budgetFiscalYear
    , budgetEditions
    , BudgetEdition (..)
    , BudgetCellKey (..)
    , createBudget
    , validateEdition
    , validateBudgetYear
    , withEdition
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Data.List.NonEmpty qualified as NonEmpty

import Domain.Book.Account (AccountId)
import Domain.Management.Error
import Domain.Management.Tags
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.Money (Money)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check)


-- | 予算のセル：勘定科目 × 期間 × 分析軸の割当。
data BudgetCellKey = BudgetCellKey {
    bcAccount :: AccountId
    , bcPeriod :: PeriodKey
    , bcTags :: LineTags
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 予算の版（当初・修正）。追記だけし、過去の版は変えない。
data BudgetEdition = BudgetEdition {
    beLabel :: Text
    , beReason :: Reason
    , beCells :: Map BudgetCellKey Money
    }
    deriving stock (Data, Eq, Generic, Show)


data Budget = Budget {
    budgetId :: BudgetId
    , budgetFiscalYear :: FiscalYearId
    , budgetEditions :: NonEmpty BudgetEdition
    }
    deriving stock (Data, Eq, Generic, Show)


createBudget :: BudgetId -> FiscalYearId -> BudgetEdition -> Budget
createBudget i fiscalYear edition = Budget i fiscalYear (edition :| [])


validateEdition :: BudgetEdition -> Validation [ManagementError] ()
validateEdition edition = check (not (isBlank (beLabel edition))) BlankBudgetLabel


-- | 予算の会計年度は、後の版でも変えられない。
validateBudgetYear :: FiscalYearId -> Budget -> Validation [ManagementError] ()
validateBudgetYear fiscalYear budget =
    check
        (budgetFiscalYear budget == fiscalYear)
        (BudgetFiscalYearMismatch (budgetId budget) (budgetFiscalYear budget) fiscalYear)


{- | 版を加える。今の版と同じ内容は足さない。並行した同じ版の片方だけを知る人がもう一度記録すると、
版の数が当てる順で変わるためである。
-}
withEdition :: BudgetEdition -> Budget -> Budget
withEdition edition budget
    | edition == NonEmpty.last (budgetEditions budget) = budget
    | otherwise = budget {budgetEditions = budgetEditions budget <> (edition :| [])}
