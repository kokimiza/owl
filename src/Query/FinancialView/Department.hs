-- | 当月の部門別の損益
module Query.FinancialView.Department
    ( ManagementRow (..)
    , managementRows
    )
where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, toGregorian)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState)
import Domain.Book.Account
    ( AccountType (..)
    , Side (..)
    , accountType
    , isProfitAndLoss
    )
import Domain.Ledger.Journal (accountingDate, amountOn, journalLines)
import Query.FinancialView.Common
import Query.FinancialView.JournalBook


-- 管理会計 ------------------------------------------------------------------

data ManagementRow = ManagementRow {
    managementLabel :: Text
    , managementSales :: Integer
    , managementExpenses :: Integer
    , managementProfit :: Integer
    , managementCount :: Int
    }
    deriving stock (Eq, Show)


-- | 部門別（未割当を含む）の当月損益。部門がなければ「未割当」1 行になる。
managementRows :: Day -> BookState -> [ManagementRow]
managementRows today state =
    sortOn managementLabel (Map.elems grouped)
    where
        (year, month, _) = toGregorian today
        grouped =
            Map.fromListWith
                merge
                [ (label, rowOf line label)
                | entry <- postedEntries state
                , let
                    (y, m, _) = toGregorian (accountingDate entry)
                , y == year && m == month
                , line <- journalLines entry
                , maybe False (isProfitAndLoss . accountType) (accountOf state line)
                , let
                    label = fromMaybe mempty (bookLineDepartment (bookLineOf state entry line))
                ]
        rowOf line label =
            ManagementRow
                label
                (if isIncome then signed else 0)
                (if isIncome then 0 else signed)
                (if isIncome then signed else negate signed)
                1
            where
                isIncome = maybe False ((== Income) . accountType) (accountOf state line)
                signed = amountOn (if isIncome then Credit else Debit) line
        merge a b =
            a {
                managementSales = managementSales a + managementSales b
                , managementExpenses = managementExpenses a + managementExpenses b
                , managementProfit = managementProfit a + managementProfit b
                , managementCount = managementCount a + managementCount b
                }
