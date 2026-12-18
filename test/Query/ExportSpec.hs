{- | 外部形式への出力（設計書 10.4、FR-EXP-001〜006・FR-INT-003）。

仕訳・確定報告・追跡情報・帳簿全体を、範囲と科目・取引先のフィルタ付きで
構造化された値として取り出せること、金額が最小通貨単位の文字列であること、
外部形式で落ちる情報が欠落として明示されることを検証する。
-}
module Query.ExportSpec (spec) where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (applyEvent, bookChart, bookCounterparties, bookLedger, bookReports)
import Domain.Book.Account
    ( Side (..)
    , accountId
    , findAccountByCode
    , parent
    )
import Domain.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    , entryId
    , findPostedEntries
    )
import Domain.Reporting (allReports, finalizedId)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Query.Export
import Query.Traceability (NodeRef (..), TraceProjection, projectTrace)
import Support.AppFixtures (Scenario (..), scenario)
import Support.History (History (..), richHistory)


field :: Text -> ExportValue -> Maybe ExportValue
field key = \case
    ValueObject pairs -> lookup key pairs
    _ -> Nothing


textField :: Text -> ExportValue -> Maybe Text
textField key value = case field key value of
    Just (ValueText text) -> Just text
    _ -> Nothing


listField :: Text -> ExportValue -> [ExportValue]
listField key value = case field key value of
    Just (ValueList values) -> values
    _ -> []


codes :: ExportDocument -> [Text]
codes = map omissionCode . documentOmissions


expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure


projectionOf :: History -> IO TraceProjection
projectionOf history =
    expectRight (projectTrace [(header, toList events) | (header, events) <- historyTxs history])


spec :: Spec
spec = do
    describe "FR-EXP-002 仕訳の出力" do
        it "exports every line with account, side, amount, currency, description and origin ids" do
            sc <- scenario
            document <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            table <- maybe (fail "no table") pure (documentTable document)
            documentRows document `shouldBe` 4
            tableColumns table
                `shouldSatisfy` \columns ->
                    all
                        (`elem` columns)
                        [ "journal_id"
                        , "line_no"
                        , "accounting_date"
                        , "account_code"
                        , "account_name"
                        , "side"
                        , "amount_minor"
                        , "currency"
                        , "description"
                        , "counterparty_id"
                        , "counterparty_name"
                        , "decision_ids"
                        , "fact_ids"
                        , "evidence_ids"
                        ]
            let
                column name =
                    fromMaybe (-1) (lookup name (zip (tableColumns table) [0 ..]))
                cell name row = row !! column name
                amounts = map (cell "amount_minor") (tableRows table)
                sides = map (cell "side") (tableRows table)
                descriptions = map (cell "description") (tableRows table)
            amounts
                `shouldBe` map
                    ValueText
                    ["100000", "100000", "60000", "60000"]
            sides
                `shouldBe` map
                    ValueText
                    ["debit", "credit", "debit", "credit"]
            descriptions
                `shouldSatisfy` all
                    (`elem` [ValueText "機材の購入", ValueText "未払金の支払"])
            map (cell "currency") (tableRows table)
                `shouldBe` replicate 4 (ValueText "JPY")
            -- 由来の識別子（判断・事実）が空でない
            map (cell "decision_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")
            map (cell "fact_ids") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")

        it "FR-INT-003 FR-EXP-006 marks the JSON envelope as a plaintext copy and lists omissions" do
            sc <- scenario
            document <- expectRight (journalExport ExportJson emptyExportScope (scState sc))
            json <- maybe (fail "no json") pure (documentJson document)
            textField "format" json `shouldBe` Just "owl-export/1"
            textField "kind" json `shouldBe` Just "journal"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            field "encrypted" json `shouldBe` Just (ValueBool False)
            let
                rows = listField "rows" json
            length rows `shouldBe` 4
            map (textField "amount_minor") rows
                `shouldBe` map Just ["100000", "100000", "60000", "60000"]
            -- 金額は JSON 数値でなく文字列（精度を失わない）
            map (field "amount_minor") rows
                `shouldSatisfy` all \case
                    Just (ValueText _) -> True
                    _ -> False
            codes document `shouldContain` ["evidence-originals"]
            csv <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            codes csv `shouldContain` ["decision-rationale", "relations"]

        it "FR-EXP-005 filters by accounting date range, account (with descendants) and counterparty" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                accountOf code = accountId <$> findAccountByCode code chart
            ranged <-
                expectRight
                    ( journalExport
                        ExportCsv
                        emptyExportScope {
                            scopeFrom = Just (fromGregorian 2027 2 11)
                            , scopeTo = Just (fromGregorian 2027 2 28)
                            }
                        state
                    )
            documentRows ranged `shouldBe` 2
            payable <- maybe (fail "no 2012") pure (accountOf "2012")
            byAccount <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just payable} state)
            documentRows byAccount `shouldBe` 2
            -- 親科目で絞ると子孫の明細も含む
            parentId <-
                maybe (fail "no parent") pure (findAccountByCode "2012" chart >>= parent)
            byParent <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just parentId} state)
            documentRows byParent `shouldSatisfy` (>= 2)
            counterparties <- pure (findAllCounterparties (bookCounterparties state))
            case counterparties of
                [] -> expectationFailure "no counterparty in scenario"
                first : _ -> do
                    byCounterparty <-
                        expectRight
                            ( journalExport
                                ExportCsv
                                emptyExportScope {
                                    scopeCounterparty = Just (counterpartyId first)
                                    }
                                state
                            )
                    documentRows byCounterparty `shouldSatisfy` (> 0)
                    documentRows byCounterparty `shouldSatisfy` (<= 4)

        it "keeps drafts, marked as drafts, instead of silently dropping them" do
            sc <- scenario
            let
                state = scState sc
                chart = bookChart state
                debit = accountId <$> findAccountByCode "1111" chart
                credit = accountId <$> findAccountByCode "2012" chart
                positive = either (const Nothing) Just (mkPositive (Money JPY 5000))
                reason = either (const Nothing) Just (mkReason "下書きの確認")
            case (debit, credit, positive, reason) of
                (Just d, Just c, Just amount, Just why) -> do
                    draft <-
                        expectRight
                            ( createDraftEntry
                                (Id (UUID.fromWords 0 0 0 77))
                                DraftInput {
                                    diKind = Regular
                                    , diDate = fromGregorian 2027 3 1
                                    , diDescription = "下書き仕訳"
                                    , diLines =
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    }
                            )
                    let
                        withDraft = applyEvent state (JournalEvent (JournalDrafted draft))
                    document <- expectRight (journalExport ExportJson emptyExportScope withDraft)
                    json <- maybe (fail "no json") pure (documentJson document)
                    let
                        rows = listField "rows" json
                        statuses = map (textField "entry_status") rows
                    length rows `shouldBe` 6
                    statuses `shouldContain` [Just "draft"]
                    statuses `shouldContain` [Just "posted"]
                _ -> expectationFailure "fixture accounts are missing"

        it "rejects the text format for journals" do
            sc <- scenario
            journalExport ExportText emptyExportScope (scState sc)
                `shouldBe` Left (UnsupportedExportFormat ExportText)

    describe "FR-EXP-003 財務情報の出力" do
        it "exports finalized reports with header metadata and figure rows" do
            history <- richHistory
            let
                state = historyState history
            document <- expectRight (reportExport ExportJson emptyExportScope Nothing state)
            json <- maybe (fail "no json") pure (documentJson document)
            let
                reports = listField "reports" json
            length reports `shouldSatisfy` (>= 1)
            case reports of
                [] -> expectationFailure "no report"
                report : _ -> do
                    textField "kind" report `shouldBe` Just "trial-balance"
                    isJust (textField "title" report) `shouldBe` True
                    isJust (textField "status" report) `shouldBe` True
                    isJust (field "range" report) `shouldBe` True
                    isJust (field "policies" report) `shouldBe` True
                    listField "limitations" report `shouldSatisfy` (not . null)
                    listField "figures" report `shouldSatisfy` (not . null)
                    map (textField "amount_minor") (listField "figures" report)
                        `shouldSatisfy` all isJust
            documentRows document `shouldSatisfy` (> 0)

        it "exports one specified report as CSV and as text" do
            history <- richHistory
            let
                state = historyState history
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    let
                        reportId = finalizedId finalized
                    csv <-
                        expectRight
                            (reportExport ExportCsv emptyExportScope (Just reportId) state)
                    table <- maybe (fail "no table") pure (documentTable csv)
                    tableColumns table
                        `shouldSatisfy` \columns ->
                            all
                                (`elem` columns)
                                ["report_id", "figure_key", "label", "amount_minor", "currency"]
                    documentRows csv `shouldSatisfy` (> 0)
                    codes csv `shouldContain` ["figure-contributions"]
                    text <-
                        expectRight
                            (reportExport ExportText emptyExportScope (Just reportId) state)
                    body <- maybe (fail "no text") pure (documentText text)
                    body `shouldSatisfy` T.isInfixOf "trial-balance"

        it "FR-EXP-005 refuses a specified report outside the range and an empty selection" do
            history <- richHistory
            let
                state = historyState history
                past =
                    emptyExportScope {
                        scopeFrom = Just (fromGregorian 2020 1 1)
                        , scopeTo = Just (fromGregorian 2020 12 31)
                        }
            case allReports (bookReports state) of
                [] -> expectationFailure "no finalized report in rich history"
                finalized : _ -> do
                    reportExport ExportCsv past (Just (finalizedId finalized)) state
                        `shouldBe` Left (ReportNotInScope (finalizedId finalized))
                    reportExport ExportCsv past Nothing state
                        `shouldBe` Left NoFinalizedReport

        it "reports no finalized report instead of an empty file" do
            sc <- scenario
            reportExport ExportCsv emptyExportScope Nothing (scState sc)
                `shouldBe` Left NoFinalizedReport

    describe "FR-EXP-004 追跡情報の出力" do
        it "exports nodes and relations with kinds, amounts and recording transactions" do
            history <- richHistory
            projection <- projectionOf history
            let
                document = traceExport emptyExportScope Nothing projection
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "trace"
            let
                nodes = listField "nodes" json
                edges = listField "edges" json
            nodes `shouldSatisfy` (not . null)
            edges `shouldSatisfy` (not . null)
            map (textField "kind") nodes `shouldSatisfy` all isJust
            map (textField "relation") edges `shouldSatisfy` all isJust
            map (textField "from") edges `shouldSatisfy` all isJust
            map (textField "to") edges `shouldSatisfy` all isJust
            codes document `shouldContain` ["evidence-originals"]
            documentRows document `shouldBe` length nodes + length edges

        it "scopes the graph to the records reachable from one node" do
            history <- richHistory
            projection <- projectionOf history
            let
                whole = traceExport emptyExportScope Nothing projection
                entries = findPostedEntries (bookLedger (historyState history))
            case entries of
                [] -> expectationFailure "no posted entry in rich history"
                entry : _ -> do
                    let
                        scoped =
                            traceExport
                                emptyExportScope
                                (Just (EntityNode (RefJournal (entryId entry))))
                                projection
                    json <- maybe (fail "no json") pure (documentJson scoped)
                    let
                        nodes = listField "nodes" json
                        displays = map (textField "display_id") nodes
                    nodes `shouldSatisfy` (not . null)
                    displays `shouldSatisfy` any isJust
                    documentRows scoped `shouldSatisfy` (< documentRows whole)

    describe "FR-EXP-001 帳簿全体の出力" do
        it "exports journal, masters, reports, evidence metadata and relations in one document" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "all"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            listField "journal" json `shouldSatisfy` (not . null)
            listField "accounts" json `shouldSatisfy` (not . null)
            listField "counterparties" json `shouldSatisfy` (not . null)
            listField "reports" json `shouldSatisfy` (not . null)
            listField "evidence" json `shouldSatisfy` (not . null)
            isJust (field "trace" json) `shouldBe` True
            -- 証憑の原本と、含めていない集約は欠落として明示する
            codes document `shouldContain` ["evidence-originals", "other-aggregates"]
            -- 証憑の所在（保存先のパス）は出さない
            map (field "location") (listField "evidence" json)
                `shouldBe` replicate (length (listField "evidence" json)) Nothing
