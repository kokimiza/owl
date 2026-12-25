-- | 仕訳の出力（FR-EXP-002、設計書 10.4）のテスト。
module Query.Export.JournalSpec (spec) where

import Data.Maybe
    ( fromMaybe
    , listToMaybe
    )
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Application.Command.Journal.CreateDraftJournal (createDraftJournal)
import Application.Port.Journal.CreateDraftJournal (CreateDraftJournalRequest (..))
import Application.Port.Resolve.Input (AxisRequest (..), LineRequest (..), TagRequest (..))
import Domain.Book
    ( applyEvent
    , bookChart
    , bookCounterparties
    , bookOffices
    )
import Domain.Book.Account
    ( Side (..)
    , accountId
    , findAccountByCode
    , parent
    )
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineInput (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Domain.Master.Office (findAllOffices, officeContent, officeId, officeName)
import Domain.Shared.Id
    ( Id (..)
    , displayId
    )
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Query.Export
import Query.Export.Fixture
import Support.AppFixtures
    ( Scenario (..)
    , draftRequest
    , envOn
    , expectCommitted
    , scenario
    )
import Support.Classification (withDimension)


spec :: Spec
spec = do
    describe "FR-EXP-002 仕訳の出力" do
        it "exports every line with account, side, amount, currency, description and origin ids" do
            sc <- scenario
            document <- expectRight (journalExport ExportCsv emptyExportScope (scState sc))
            table <- maybe (fail "no table") pure (documentTable document)
            documentRows document `shouldBe` Just 4
            tableColumns table
                `shouldSatisfy` \columns ->
                    all
                        (`elem` columns)
                        [ "journal_id"
                        , "line_no"
                        , "accounting_date"
                        , "account_code"
                        , "account_name"
                        , "side_label"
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
                -- 列がなければ、どの期待とも一致しない値にする
                cell name row = fromMaybe (ValueText "<no such column>") (lookup name (zip (tableColumns table) row))
                amounts = map (cell "amount_minor") (tableRows table)
                sides = map (cell "side_label") (tableRows table)
                descriptions = map (cell "description") (tableRows table)
            amounts
                `shouldBe` map
                    ValueText
                    ["100000", "100000", "60000", "60000"]
            sides
                `shouldBe` map
                    ValueText
                    ["借方", "貸方", "借方", "貸方"]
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
            -- 人間向けCSV：日本語列名・借方/貸方金額・税区分・証憑・要確認・根拠・導出方法
            tableHeaders table
                `shouldSatisfy` \headers ->
                    all
                        (`elem` headers)
                        [ "会計日"
                        , "勘定科目名"
                        , "借方金額（円）"
                        , "貸方金額（円）"
                        , "消費税区分"
                        , "証憑ファイル名"
                        , "要確認"
                        , "根拠"
                        , "導出方法"
                        ]
            map (cell "debit_amount_yen") (tableRows table)
                `shouldBe` map ValueText ["100000", "", "60000", ""]
            map (cell "credit_amount_yen") (tableRows table)
                `shouldBe` map ValueText ["", "100000", "", "60000"]
            map (cell "derivation") (tableRows table)
                `shouldSatisfy` all (/= ValueText "")

        it "FR-MGT-001 FR-EXP-002 exports the office, the department and the analysis axes of each line" do
            state <- withDimension
            office <- maybe (fail "no office") pure (listToMaybe (findAllOffices (bookOffices state)))
            let
                assigned =
                    [ TagRequest OfficeAxisRequest (displayId (officeId office))
                    , TagRequest (DimensionAxisRequest "製品") "A"
                    ]
                line account side = LineRequest account side 100 Nothing Nothing Nothing Nothing Nothing
                request =
                    draftRequest {
                        cjLines = [line "5110" Debit assigned, line "1011" Credit []]
                        }
            c <- expectCommitted (createDraftJournal (envOn 90) state request)
            csv <- expectRight (journalExport ExportCsv emptyExportScope (committedState c))
            table <- maybe (fail "no table") pure (documentTable csv)
            let
                cells name = [value | row <- tableRows table, (column, value) <- zip (tableColumns table) row, column == name]
            cells "office_name" `shouldBe` map ValueText [officeName (officeContent office), ""]
            cells "dimension_labels" `shouldBe` map ValueText ["製品=A 製品 A", ""]
            json <-
                expectRight (journalExport ExportJson emptyExportScope (committedState c))
                    >>= maybe (fail "no json") pure . documentJson
            map (map (textField "value_code") . listField "dimensions") (listField "rows" json)
                `shouldBe` [[Just "A"], []]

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
            documentRows ranged `shouldBe` Just 2
            payable <- maybe (fail "no 2012") pure (accountOf "2012")
            byAccount <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just payable} state)
            documentRows byAccount `shouldBe` Just 2
            -- 親科目で絞ると子孫の明細も含む
            parentId <-
                maybe (fail "no parent") pure (findAccountByCode "2012" chart >>= parent)
            byParent <-
                expectRight
                    (journalExport ExportCsv emptyExportScope {scopeAccount = Just parentId} state)
            documentRows byParent `shouldSatisfy` maybe False (>= 2)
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
                    documentRows byCounterparty `shouldSatisfy` maybe False (> 0)
                    documentRows byCounterparty `shouldSatisfy` maybe False (<= 4)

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
                                        [ LineInput d Nothing Debit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        , LineInput c Nothing Credit amount Nothing Nothing Nothing Nothing emptyLineTags
                                        ]
                                    , diOrigin = Manual why
                                    , diPostingKey = Nothing
                                    , diReversal = Nothing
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
