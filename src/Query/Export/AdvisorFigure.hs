-- | 専門家に見せる資料の数字
module Query.Export.AdvisorFigure
    ( advisorFigures
    , figureValue
    )
where

import Data.Maybe (isNothing)
import Data.Time.Calendar (toGregorian)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger)
import Domain.Book.Account
    ( AccountType (Asset, Equity, Income, Liability)
    , Side (..)
    , accountId
    , accountType
    , code
    , deriveNormalBalance
    , findAccount
    , name
    )
import Domain.Ledger.Journal
    ( accountingDate
    , amountOn
    , findPostedEntries
    , journalLines
    , lineAccount
    )
import Query.Export.AdvisorDocument
import Query.Export.AdvisorFigure.Account
import Query.Export.AdvisorFigure.ConsumptionTax
import Query.Export.AdvisorFigure.Equity
import Query.Export.Document
import Query.Export.Total
import Query.Export.Value
import Query.FilingForm (FilingForm (..), coversYear, findFormField)

import Domain.Book.Account qualified as Account


{- | 数字の導出：確定仕訳だけを集計し、下書きは要確認に回す。
貸借対照表系の書類は範囲末日時点の残高、損益系は範囲内の増減、
消費税は記録された税務判定の集計（判定がない数字は作らない）。
各数字に構成要素（仕訳 ID・明細数）と導出方法を添える。
-}
advisorFigures :: ExportScope -> AdvisorDocument -> BookState -> [ExportValue]
advisorFigures scope document state = case document of
    AdvisorConsumptionTax -> consumptionFigures scope state
    AdvisorBlueReturn -> balanceFigures <> flowFigures
    AdvisorIncomeExpense -> flowFigures
    AdvisorCorporateStatements -> balanceFigures <> flowFigures
    AdvisorAccountBreakdown -> breakdownFigures
    AdvisorBusinessOverview -> balanceFigures <> flowFigures
    where
        posted = findPostedEntries (bookLedger state)
        inScope entry = inRange scope (accountingDate entry)
        asOf entry = all (accountingDate entry <=) (scopeTo scope)
        openingTotals =
            Map.fromList
                [ (accountId account, totals)
                | (account, totals, _) <- totalsByAccount state (filter beforeScope posted)
                ]
        beforeScope entry = all (accountingDate entry <) (scopeFrom scope)
        accountFigures entries types =
            [ figureValue (formFieldOf account) (openingOf account) account totals entryIds
            | (account, totals, entryIds) <- totalsByAccount state entries
            , accountType account `elem` types
            ]
        openingOf account = case Map.lookup (accountId account) openingTotals of
            Nothing -> 0
            Just (debit, credit, _) -> deriveNormalBalance account debit credit
        -- 欄の対応は、様式が対象とする 1 年分（1 月 1 日から 12 月 31 日）の範囲でだけ付ける
        formFieldOf account
            | document == AdvisorAccountBreakdown =
                findFormField AccountBreakdownForm (accountType account) (name account)
            | otherwise = do
                form <- case document of
                    AdvisorBlueReturn -> Just BlueReturnForm
                    AdvisorIncomeExpense -> Just IncomeExpenseForm
                    _ -> Nothing
                (from, to) <- (,) <$> scopeFrom scope <*> scopeTo scope
                let
                    (year, fromMonth, fromDay) = toGregorian from
                    (toYear, toMonth, toDay) = toGregorian to
                if coversYear year && (fromMonth, fromDay) == (1, 1) && (toYear, toMonth, toDay) == (year, 12, 31)
                    then findFormField form (accountType account) (name account)
                    else Nothing
        balanceFigures =
            accountFigures (filter asOf posted) [Asset, Liability, Equity]
                <> derivedFigures
                <> equityChangeFigures
        flowFigures = accountFigures (filter inScope posted) [Income, Account.Expense]
        breakdownFigures = accountFigures (filter asOf posted) [Asset, Liability, Equity, Income, Account.Expense]
        -- 利益は純資産の科目に記録されないため、貸借を合わせる派生の行として示す
        profitOf entries =
            sum
                [ amountOn Credit line
                | entry <- entries
                , line <- journalLines entry
                , Just account <- [findAccount (lineAccount line) (bookChart state)]
                , accountType account `elem` [Income, Account.Expense]
                ]
        retainedEarnings = profitOf (filter beforeScope posted)
        currentProfit = profitOf (filter inScope posted)
        derivedFigures
            | isNothing (scopeFrom scope) = []
            | otherwise =
                [ derivedFigure "derived:retained-earnings" "繰越利益（期首までの利益）" retainedEarnings retainedEarnings
                , derivedFigure "derived:current-profit" "当期純利益" 0 currentProfit
                ]
        equityChangeFigures
            | document /= AdvisorCorporateStatements || isNothing (scopeFrom scope) = []
            | otherwise =
                [ equityChangeFigure
                    ("account:" <> code account)
                    (name account)
                    (openingOf account)
                    (normalOf account totals)
                | (account, totals, _) <- totalsByAccount state (filter asOf posted)
                , accountType account == Equity
                ]
                    <> [ equityChangeFigure "derived:retained-earnings" "繰越利益剰余金" retainedEarnings retainedEarnings
                       , equityChangeFigure "derived:current-profit" "当期純利益" 0 currentProfit
                       ]
                    <> equityChangeDetails state (filter inScope posted)
        normalOf account (debit, credit, _) = deriveNormalBalance account debit credit
