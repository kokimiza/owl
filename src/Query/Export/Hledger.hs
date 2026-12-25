-- | hledger 形式の出力（FR-INT-001）
module Query.Export.Hledger
    ( hledgerExport
    , hledgerEntry
    , hledgerPosting
    , accountPath
    , hledgerAccountComponent
    , hledgerDescription
    , hledgerTagValue
    )
where

import Data.List (partition, sortOn)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookChart, bookCounterparties, bookLedger)
import Domain.Book.Account
    ( Account
    , accountId
    , findAccount
    , findSubaccount
    , name
    , parent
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


-- hledger 形式の出力（FR-INT-001） ----------------------------------
--
-- journal 形式（hledger.org の journal manual / SPEC-journal、2026-12-19 確認）：
-- 日付行（YYYY-MM-DD、任意で状態記号 !・摘要・; コメント）、明細行は字下げして
-- 科目名（単一空白まで、階層は : 区切り）、2 つ以上の空白、符号付き金額。
-- 取引内の金額合計はゼロでなければならない。借方を正、貸方を負とし、
-- 金額は最小単位（JPY は円）の整数に通貨コードを付ける。
-- 摘要・科目名の ;・改行・連続空白・: は形式を壊すので置き換える。
-- 貸借の合わない下書きは hledger が読めないため出さず、件数をコメントに明示する。

hledgerExport :: ExportScope -> BookState -> Either ExportError ExportDocument
hledgerExport scope state = do
    refusePartialScope scope
    entries <- traverse (hledgerEntry state) included
    pure
        ExportDocument {
            documentKind = "hledger"
            , documentFormat = ExportHledgerFormat
            , documentTable = Nothing
            , documentJson = Nothing
            , documentText = Just (T.unlines (header <> concat entries))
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
            [ "; owl export hledger: a copy of the OWL ledger, not the original (FR-INT-003)"
            , "; plaintext, not encrypted. Amounts are signed minor units (JPY = yen); debit is positive."
            , "; drafts are marked ! and unbalanced drafts are excluded: "
                <> T.show (length excluded)
                <> " excluded"
            , "; omissions: decision rationale, relations, evidence originals (see owl export inspection)"
            , "commodity 1000. JPY"
            , ""
            ]


hledgerEntry :: BookState -> JournalEntry -> Either ExportError [Text]
hledgerEntry state entry = do
    postings <- traverse (hledgerPosting state entry) (journalLines entry)
    pure $
        [ dayText (accountingDate entry)
            <> statusMark
            <> " "
            <> hledgerDescription (description entry)
            <> "  ; owl_entry:"
            <> idText (entryId entry)
            <> ", owl_kind:"
            <> entryKindCode (entryKind entry)
            <> ", owl_status:"
            <> entryStatusCode (entryStatus entry)
        ]
            <> postings
            <> [""]
    where
        statusMark = case entryStatus entry of
            Draft -> " !"
            Posted -> " *"


hledgerPosting :: BookState -> JournalEntry -> JournalLine -> Either ExportError Text
hledgerPosting state _entry line = do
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
        path =
            T.intercalate
                ":"
                ( map hledgerAccountComponent (accountPath state account)
                    <> maybe [] (\sub -> [hledgerAccountComponent (subaccountName sub)]) subaccount
                )
        amount = toMoney (lineAmount line)
        signed = signedAmount line
        comment =
            T.concat
                [ maybe
                    ""
                    (\cp -> "  ; counterparty:" <> hledgerTagValue (counterpartyName (counterpartyContent cp)))
                    counterparty
                , maybe "" (\memo -> "  ; memo:" <> hledgerTagValue memo) (lineMemo line)
                ]
    pure
        ( "    "
            <> path
            <> "  "
            <> T.show signed
            <> " "
            <> currencyText amount
            <> comment
        )


-- | 科目の階層（根からその科目まで）。循環していても止まるよう辿った科目を覚える。
accountPath :: BookState -> Account -> [Text]
accountPath state = go []
    where
        go seen account
            | accountId account `elem` seen = [name account]
            | otherwise = case parent account >>= \p -> findAccount p (bookChart state) of
                Nothing -> [name account]
                Just parentAccount -> go (accountId account : seen) parentAccount <> [name account]


-- | 科目名の 1 要素：区切り文字（:・;・改行・連続空白・括弧の先頭）を潰す。
hledgerAccountComponent :: Text -> Text
hledgerAccountComponent raw =
    let
        cleaned =
            T.unwords . T.words $
                T.map
                    ( \case
                        ':' -> '：'
                        ';' -> '；'
                        '[' -> '［'
                        ']' -> '］'
                        '(' -> '（'
                        ')' -> '）'
                        c -> c
                    )
                    raw
    in
        if T.null cleaned then "unnamed" else cleaned


hledgerDescription :: Text -> Text
hledgerDescription raw =
    let
        cleaned = T.unwords . T.words $ T.map (\c -> if c == ';' then '；' else c) raw
    in
        if T.null cleaned
            then "(no description)"
            else
                -- 先頭の括弧は取引コードとして読まれるため、空のコードを置いて摘要をそのまま残す
                if T.isPrefixOf "(" cleaned then "() " <> cleaned else cleaned


-- | タグの値：カンマと改行で終わってしまうため置き換える。
hledgerTagValue :: Text -> Text
hledgerTagValue =
    T.unwords
        . T.words
        . T.map
            ( \case
                ',' -> '、'
                '[' -> '［'
                ']' -> '］'
                c -> c
            )
