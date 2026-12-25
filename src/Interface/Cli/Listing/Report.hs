-- | 未消込・報告・締めの検証の照会の構文（設計書 11.2、11.4）。
module Interface.Cli.Listing.Report
    ( items
    , statementKinds
    , statements
    , closingCheck
    )
where

import Control.Monad (guard)
import Data.Maybe (isJust, isNothing)

import Data.Text qualified as T

import Interface.Cli.Args
import Interface.Cli.Listing.Syntax
import Interface.Cli.Listing.Type


items :: [String] -> Maybe (FilePath, Listing)
items args = do
    (book, a) <-
        parsed ["--overdue", "--all"] [] ["--account", "--counterparty", "--as-of", "--at"] args
    guard (null (positional a))
    asOf <- optionalDay "--as-of" a
    pure
        ( book
        , OpenItems
            ( ItemQuery
                (text "--account" a)
                (text "--counterparty" a)
                (flag "--overdue" a)
                asOf
                (text "--at" a)
                (flag "--all" a)
            )
        )


statementKinds :: [(String, StatementKind)]
statementKinds =
    [ ("tb", TrialBalanceTable)
    , ("bs", BalanceSheetTable)
    , ("pl", IncomeStatementTable)
    , ("journal", JournalTable)
    , ("ledger", LedgerTable)
    ]


{- | 確定していない報告の表示。期間は会計期間か日付で指定する。貸借対照表・試算表・元帳は @--as-of@ の時点（元帳はその日までの記録）、
損益計算書は期間を要る。元帳は科目を要る。
-}
statements :: StatementKind -> [String] -> Maybe (FilePath, Listing)
statements kind args = do
    (book, a) <-
        parsed
            ["--include-drafts" | kind /= LedgerTable]
            []
            (["--period", "--from", "--to", "--at"] <> ["--as-of" | pointInTime])
            args
    account <- case (kind, positional a) of
        (LedgerTable, [one]) -> Just (Just (T.pack one))
        (LedgerTable, _) -> Nothing
        (_, []) -> Just Nothing
        _ -> Nothing
    from <- optionalDay "--from" a
    to <- optionalDay "--to" a
    asOf <- optionalDay "--as-of" a
    let
        period = text "--period" a
        dated = isJust from || isJust to
    guard (length (filter id [isJust period, dated, isJust asOf]) <= 1)
    guard (ordered from to)
    -- 貸借対照表は時点の表なので、始まりの日を受け付けない
    guard (kind /= BalanceSheetTable || isNothing from)
    pure
        ( book
        , Statements
            ( StatementQuery
                kind
                period
                from
                (maybe to Just asOf)
                (text "--at" a)
                (flag "--include-drafts" a)
                account
            )
        )
    where
        pointInTime = kind `elem` [TrialBalanceTable, BalanceSheetTable, LedgerTable]


-- | @owl close <期間> | --year <年度> --dry-run@。承認（@--ack@）は確定するときに付けるので受け付けない。
closingCheck :: [String] -> Maybe (FilePath, Listing)
closingCheck args = do
    (book, a) <- parsed ["--dry-run"] [] ["--year"] args
    target <- case (positional a, text "--year" a) of
        ([period], Nothing) -> Just (Left (T.pack period))
        ([], Just year) -> Just (Right year)
        _ -> Nothing
    pure (book, ClosingCheck target)
