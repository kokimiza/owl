-- | 総勘定元帳と補助元帳
module Query.FinancialView.Ledger
    ( LedgerRow (..)
    , generalLedger
    , accountLedgerIn
    , SubledgerRow (..)
    , subledger
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (groupBy, mapAccumL, sortOn)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book
    ( BookState
    , bookChart
    )
import Domain.Book.Account
    ( AccountId
    , Side (..)
    , code
    , deriveNormalSide
    , findAccount
    , name
    )
import Domain.Ledger.Journal
    ( EntryId
    , accountingDate
    , amountOn
    , description
    , entryId
    , journalLines
    , lineAmount
    , lineNo
    , lineSide
    )
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Money (minor, toMoney)
import Query.FinancialView.Common
import Query.FinancialView.JournalBook


-- 総勘定元帳・補助元帳 ------------------------------------------------------

data LedgerRow = LedgerRow {
    ledgerDate :: Day
    , ledgerEntry :: EntryId
    , ledgerAccountCode :: Text
    , ledgerAccountName :: Text
    , ledgerSubaccountName :: Maybe Text
    , ledgerCounterAccounts :: [Text]
    , ledgerDescription :: Text
    , ledgerCounterparty :: Maybe Text
    , ledgerDebit :: Integer
    , ledgerCredit :: Integer
    , ledgerRunningBalance :: Integer
    -- ^ その科目の通常残高側を正とした累計
    }
    deriving stock (Eq, Show)


generalLedger :: BookState -> [LedgerRow]
generalLedger state = concatMap accountRows grouped
    where
        flat =
            sortOn
                (\(entry, line) -> (codeOf line, accountingDate entry, entryId entry, lineNo line))
                [ (entry, line)
                | entry <- postedEntries state
                , line <- journalLines entry
                ]
        grouped = groupBy (\a b -> codeOf (snd a) == codeOf (snd b)) flat
        codeOf line = maybe mempty code (accountOf state line)
        accountRows = snd . mapAccumL step 0
            where
                step running (entry, line) =
                    let
                        amount = minor (toMoney (lineAmount line))
                        delta = amountOn (maybe Debit deriveNormalSide (accountOf state line)) line
                        running' = running + delta
                        row =
                            LedgerRow
                                (accountingDate entry)
                                (entryId entry)
                                (codeOf line)
                                (maybe mempty name (accountOf state line))
                                (bookLineSubaccountName (bookLineOf state entry line))
                                ( nubOrd
                                    [ maybe mempty name (accountOf state other)
                                    | other <- journalLines entry
                                    , lineSide other /= lineSide line
                                    ]
                                )
                                (description entry)
                                (counterpartyNameOf state line)
                                (if lineSide line == Debit then amount else 0)
                                (if lineSide line == Credit then amount else 0)
                                running'
                    in
                        (running', row)


-- | 期間の、一つの科目の元帳。残高は期間の前からの累計。
accountLedgerIn :: DateRange -> AccountId -> BookState -> [LedgerRow]
accountLedgerIn range account state =
    [ row
    | row <- generalLedger state
    , containsDay range (ledgerDate row)
    , Just (ledgerAccountCode row) == (code <$> findAccount account (bookChart state))
    ]


data SubledgerRow = SubledgerRow {
    subledgerAccountCode :: Text
    , subledgerAccountName :: Text
    , subledgerLabel :: Text
    -- ^ 補助科目名または取引先名
    , subledgerDebit :: Integer
    , subledgerCredit :: Integer
    , subledgerBalance :: Integer
    -- ^ その科目の通常残高側を正とした残高
    , subledgerCount :: Int
    , subledgerLastDate :: Maybe Day
    }
    deriving stock (Eq, Show)


subledger :: BookState -> [SubledgerRow]
subledger state =
    sortOn (\r -> (subledgerAccountCode r, subledgerLabel r)) (Map.elems grouped)
    where
        grouped =
            Map.fromListWith
                merge
                [ ((codeOf line, label), rowOf entry line label)
                | entry <- postedEntries state
                , line <- journalLines entry
                , Just label <- [labelOf entry line]
                ]
        codeOf line = maybe mempty code (accountOf state line)
        labelOf entry line =
            case bookLineSubaccountName (bookLineOf state entry line) of
                Just sub -> Just sub
                Nothing -> counterpartyNameOf state line
        rowOf entry line label =
            SubledgerRow
                (codeOf line)
                (maybe mempty name (accountOf state line))
                label
                (if lineSide line == Debit then amount else 0)
                (if lineSide line == Credit then amount else 0)
                (amountOn (maybe Debit deriveNormalSide (accountOf state line)) line)
                1
                (Just (accountingDate entry))
            where
                amount = minor (toMoney (lineAmount line))
        merge a b =
            a {
                subledgerDebit = subledgerDebit a + subledgerDebit b
                , subledgerCredit = subledgerCredit a + subledgerCredit b
                , subledgerBalance = subledgerBalance a + subledgerBalance b
                , subledgerCount = subledgerCount a + subledgerCount b
                , subledgerLastDate = max (subledgerLastDate a) (subledgerLastDate b)
                }
