-- | 当月の損益と、今日の時点の主な残高
module Query.FinancialView.Dashboard
    ( DashboardView (..)
    , monthlyDashboard
    )
where

import Data.Time.Calendar (Day, toGregorian)

import Data.Set qualified as Set

import Domain.Book (BookState, bookChart, bookLedger)
import Domain.Book.Account (AccountType (..), accountType)
import Domain.Book.StandardChart (StandardGroup (..), findStandardGroup)
import Domain.Ledger.Journal
    ( accountingDate
    , findDraftEntries
    , journalLines
    , lineAccount
    , signedAmount
    )
import Query.FinancialView.Common
import Query.FinancialView.Pending


-- 月次ダッシュボード --------------------------------------------------------

data DashboardView = DashboardView {
    dashboardMonth :: (Integer, Int)
    , dashboardSales :: Integer
    , dashboardExpenses :: Integer
    , dashboardProfit :: Integer
    , dashboardCash :: Integer
    , dashboardReceivables :: Integer
    , dashboardPayables :: Integer
    , dashboardDraftCount :: Int
    , dashboardPendingCount :: Int
    , dashboardPostedThisMonth :: Int
    }
    deriving stock (Eq, Show)


monthlyDashboard :: Day -> BookState -> DashboardView
monthlyDashboard today state =
    DashboardView
        (year, month)
        sales
        expenses
        (sales - expenses)
        (balanceOf CashAndEquivalents)
        (balanceOf TradeReceivables)
        (negate (balanceOf TradePayables))
        (length (findDraftEntries (bookLedger state)))
        (length (pendingItems today state))
        (length [entry | entry <- postedEntries state, inMonth entry])
    where
        (year, month, _) = toGregorian today
        inMonth entry = let (y, m, _) = toGregorian (accountingDate entry) in y == year && m == month
        monthLines =
            [ (entry, line)
            | entry <- postedEntries state
            , inMonth entry
            , line <- journalLines entry
            ]
        signedFor types =
            sum
                [ signedAmount line
                | (_, line) <- monthLines
                , maybe False ((`elem` types) . accountType) (accountOf state line)
                ]
        sales = negate (signedFor [Income])
        expenses = signedFor [Expense]
        balanceOf group =
            sum
                [ signedAmount line
                | entry <- postedEntries state
                , accountingDate entry <= today
                , line <- journalLines entry
                , Set.member (lineAccount line) accounts
                ]
            where
                accounts = findStandardGroup group (bookChart state)
