-- | Beancount 形式の出力（FR-INT-001）
module Query.Export.Beancount
    ( beancountExport
    , beancountRoot
    , beancountAccountName
    , beancountOpens
    , beancountEntry
    , beancountPosting
    , beancountString
    )
where

import Data.List (partition, sortOn)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookCounterparties, bookLedger)
import Domain.Book.Account
    ( Account
    , AccountType (Asset, Equity, Income, Liability)
    , accountId
    , accountType
    , code
    , findAccount
    , findSubaccount
    , name
    , subaccountName
    )
import Domain.Ledger.Journal
    ( EntryStatus (..)
    , JournalEntry
    , JournalLine
    , accountingDate
    , description
    , entryId
    , entryKind
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , isBalanced
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineMemo
    , lineSubaccount
    , signedAmount
    )
import Domain.Master.Counterparty (CounterpartyInput (..), counterpartyContent, findCounterparty)
import Domain.Shared.Money (toMoney)
import Query.Export.Document
import Query.Export.JournalWord
import Query.Export.Value

import Domain.Book.Account qualified as Account


-- Beancount 形式の出力（FR-INT-001） --------------------------------
--
-- 形式（beancount.github.io の Beancount Language Syntax、2026-12-24 確認）：
-- 科目名は 5 つの根（Assets・Liabilities・Equity・Income・Expenses）で始まる
-- コロン区切りで、各要素は英大文字か数字で始まり、英数字と - だけが使える。
-- 日本語の科目名はそのまま使えないため、科目コードを要素にし、名前は
-- open のメタデータに残す。取引は日付・状態記号（確定 *、下書き !）・
-- 引用符の摘要、明細は字下げして科目と符号付き金額。借方を正、貸方を負とし、
-- 金額は最小単位（JPY は円）の整数に通貨コードを付ける。
-- 取引先・メモ・owl の ID はメタデータに残す。貸借の合わない下書きは
-- Beancount が読めないため出さず、件数をコメントに明示する。

beancountExport :: ExportScope -> BookState -> Either ExportError ExportDocument
beancountExport scope state = do
    refusePartialScope scope
    entries <- traverse (beancountEntry state) included
    opens <- beancountOpens state included
    pure
        ExportDocument {
            documentKind = "beancount"
            , documentFormat = ExportBeancountFormat
            , documentTable = Nothing
            , documentJson = Nothing
            , documentText = Just (T.unlines (header <> opens <> [""] <> concat entries))
            , documentRows = Just (length included)
            , documentOmissions =
                [ OmissionHledgerDetails
                , OmissionDecisionRationale
                , OmissionRelations
                , OmissionEvidenceOriginals
                ]
            }
    where
        candidates =
            sortOn
                (\entry -> (accountingDate entry, entryId entry))
                [ entry
                | entry <- findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state)
                , inRange scope (accountingDate entry)
                ]
        (included, excluded) = partition isBalanced candidates
        header =
            [ "; owl export beancount: a copy of the OWL ledger, not the original (FR-INT-003)"
            , "; plaintext, not encrypted. Amounts are signed minor units (JPY = yen); debit is positive."
            , "; account names are in the open metadata; the account element is the OWL account code."
            , "; drafts are marked ! and unbalanced drafts are excluded: "
                <> T.show (length excluded)
                <> " excluded"
            , "; omissions: decision rationale, relations, evidence originals (see owl export inspection)"
            , "option \"operating_currency\" \"JPY\""
            , ""
            ]


beancountRoot :: AccountType -> Text
beancountRoot = \case
    Asset -> "Assets"
    Liability -> "Liabilities"
    Equity -> "Equity"
    Income -> "Income"
    Account.Expense -> "Expenses"


beancountAccountName :: Account -> Text
beancountAccountName account = beancountRoot (accountType account) <> ":A" <> code account


beancountOpens :: BookState -> [JournalEntry] -> Either ExportError [Text]
beancountOpens state entries = case entries of
    [] -> pure []
    first : _ -> do
        accounts <-
            traverse
                ( \line ->
                    maybe
                        (Left (UnknownExportAccount (lineAccount line)))
                        Right
                        (findAccount (lineAccount line) (bookChart state))
                )
                (concatMap journalLines entries)
        pure
            [ line
            | account <- nubOrdOn accountId accounts
            , line <-
                [ dayText (accountingDate first)
                    <> " open "
                    <> beancountAccountName account
                    <> " JPY"
                , "  name: " <> beancountString (name account)
                , "  owl_account_code: " <> beancountString (code account)
                ]
            ]


beancountEntry :: BookState -> JournalEntry -> Either ExportError [Text]
beancountEntry state entry = do
    postings <- traverse (beancountPosting state) (journalLines entry)
    pure $
        [ dayText (accountingDate entry)
            <> statusMark
            <> " "
            <> beancountString (description entry)
        , "  owl_entry: " <> beancountString (idText (entryId entry))
        , "  owl_kind: " <> beancountString (entryKindCode (entryKind entry))
        , "  owl_status: " <> beancountString (entryStatusCode (entryStatus entry))
        ]
            <> concat postings
            <> [""]
    where
        statusMark = case entryStatus entry of
            Draft -> " !"
            Posted -> " *"


beancountPosting :: BookState -> JournalLine -> Either ExportError [Text]
beancountPosting state line = do
    account <-
        maybe
            (Left (UnknownExportAccount (lineAccount line)))
            Right
            (findAccount (lineAccount line) (bookChart state))
    subaccount <- case lineSubaccount line of
        Nothing -> Right Nothing
        Just subId ->
            maybe
                (Left (UnknownExportSubaccount subId))
                (Right . Just)
                (findSubaccount (lineAccount line) subId (bookChart state))
    counterparty <- case lineCounterparty line of
        Nothing -> Right Nothing
        Just counterpartyId' ->
            maybe
                (Left (UnknownExportCounterparty counterpartyId'))
                (Right . Just)
                (findCounterparty counterpartyId' (bookCounterparties state))
    let
        amount = toMoney (lineAmount line)
        signed = signedAmount line
    pure $
        [ "  "
            <> beancountAccountName account
            <> "  "
            <> T.show signed
            <> " "
            <> currencyText amount
        ]
            <> ["    subaccount: " <> beancountString (subaccountName sub) | Just sub <- [subaccount]]
            <> [ "    counterparty: "
                    <> beancountString (counterpartyName (counterpartyContent cp))
               | Just cp <- [counterparty]
               ]
            <> ["    memo: " <> beancountString memo | Just memo <- [lineMemo line]]


-- | 引用符の文字列：引用符とバックスラッシュと改行を逃がす。
beancountString :: Text -> Text
beancountString raw =
    "\""
        <> T.concatMap
            ( \case
                '"' -> "\\\""
                '\\' -> "\\\\"
                '\n' -> " "
                '\r' -> " "
                c -> T.singleton c
            )
            raw
        <> "\""
