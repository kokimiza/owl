-- | 管理会計の照会の絞り込みと、選べる対象
module Query.ManagementView.Selection
    ( ManagementSelection (..)
    , defaultSelection
    , ManagementOptions (..)
    , managementOptions
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger, bookManagement)
import Domain.Book.Account (AccountId, accountId, code, findAllAccounts, name, postable)
import Domain.Ledger.JournalEntry (accountingDate, findPostedEntries)
import Domain.Management
    ( BudgetCellKey (..)
    , BudgetEdition (..)
    , budgetEditions
    , departmentContent
    , departmentId
    , departmentName
    , findAllBudgets
    , findAllDepartments
    )
import Domain.Management.Tags (BudgetId, DepartmentId, PeriodKey, periodKeyOfDay)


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
