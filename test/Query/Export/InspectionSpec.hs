-- | 完全な税務調査向けの出力（FR-INS-005、設計書 6.20.8）のテスト。
module Query.Export.InspectionSpec (spec) where

import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookCounterparties)
import Domain.Master.Counterparty (counterpartyId, findAllCounterparties)
import Query.Export
import Query.Export.Fixture
import Support.AppFixtures (Scenario (..), scenario)
import Support.Fixtures (expectJust)
import Support.History (History (..), richHistory)


spec :: Spec
spec = do
    describe "FR-INS-005 完全な税務調査向けの出力" do
        it
            "includes accounting records, decisions, tax and preservation assessments, corrections and the audit trail"
            do
                history <- richHistory
                projection <- projectionOf history
                document <-
                    expectRight
                        (inspectionExport ExportJson emptyExportScope (historyState history) projection)
                json <- maybe (fail "no json") pure (documentJson document)
                textField "kind" json `shouldBe` Just "inspection"
                field "copy_not_original" json `shouldBe` Just (ValueBool True)
                field "encrypted" json `shouldBe` Just (ValueBool False)
                listField "journal" json `shouldSatisfy` (not . null)
                listField "decisions" json `shouldSatisfy` (not . null)
                isJust (field "tax" json) `shouldBe` True
                isJust (field "preservation" json) `shouldBe` True
                isJust (field "taxpayer" json) `shouldBe` True
                listField "legal_rules" json `shouldSatisfy` (not . null)
                -- 訂正・取消の履歴と監査の証跡（関係・記録 Tx）
                isJust (field "corrections" json) `shouldBe` True
                isJust (field "audit_trail" json) `shouldBe` True
                isJust (field "needs_review" json) `shouldBe` True
                -- 原本そのものは含めず、欠落として明示する（原本は compliance export）
                codes document `shouldContain` ["evidence-originals"]
                codes document `shouldNotContain` ["other-aggregates"]
                map (field "location") (listField "evidence" json)
                    `shouldBe` replicate (length (listField "evidence" json)) Nothing
        it "includes assets, clearings, reconciliations, contracts and members like the whole-book export" do
            history <- richHistory
            projection <- projectionOf history
            inspection <-
                expectRight (inspectionExport ExportJson emptyExportScope (historyState history) projection)
            whole <- expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson inspection)
            field "aggregates" json `shouldBe` (field "aggregates" =<< documentJson whole)
            traverse_
                (\key -> (key, isJust (field key =<< field "aggregates" json)) `shouldBe` (key, True))
                ["asset", "clearing", "reconciliation", "contract", "membership"]
            -- 伏せた欄の欠落も同じく示す
            codes inspection `shouldContain` ["authentication-material"]
        it "shows where each original was last seen, without its sealed locator or custodian" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (inspectionExport ExportJson emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            let
                locations = listField "storage" json
            locations `shouldSatisfy` (not . null)
            traverse_
                ( \location -> do
                    traverse_
                        (\key -> (key, isJust (field key location)) `shouldBe` (key, True))
                        [ "location_id"
                        , "evidence_id"
                        , "provider_type"
                        , "availability"
                        , "observed_at"
                        , "last_verified_at"
                        , "verifications"
                        ]
                    texts "locator" location `shouldBe` []
                    texts "custodian" location `shouldBe` []
                )
                locations
            codes document `shouldContain` ["storage-locations"]
        it "renders a text summary and refuses csv and partial filters" do
            sc <- scenario
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight
                    (inspectionExport ExportText emptyExportScope (historyState history) projection)
            body <- maybe (fail "no text") pure (documentText document)
            body `shouldSatisfy` T.isInfixOf "税務調査向け出力"
            traverse_
                (\label -> body `shouldSatisfy` T.isInfixOf label)
                ["固定資産：", "消込：", "照合：", "契約：", "原本の保存先：", "構成員："]
            inspectionExport ExportCsv emptyExportScope (scState sc) projection
                `shouldBe` Left (UnsupportedExportFormat ExportCsv)
            case findAllCounterparties (bookCounterparties (scState sc)) of
                [] -> expectationFailure "no counterparty"
                first : _ ->
                    inspectionExport
                        ExportJson
                        emptyExportScope {scopeCounterparty = Just (counterpartyId first)}
                        (scState sc)
                        projection
                        `shouldBe` Left UnsupportedExportScope

    describe "FR-INS-005 一式に同梱する表" do
        it "balances the balance sheet with the derived profit rows" do
            state <- withEquity
            tables <- expectRight (statementTables year2027 state)
            sheet <- expectJust "balance sheet" (lookup "04_貸借対照表.csv" tables)
            let
                cell column row = lookup column (zip (tableColumns sheet) row)
                total kinds =
                    sum
                        [ read (T.unpack value) :: Integer
                        | row <- tableRows sheet
                        , Just (ValueText kind) <- [cell "account_type_label" row]
                        , kind `elem` (kinds :: [Text])
                        , Just (ValueText value) <- [cell "amount_yen" row]
                        ]
            total ["純資産"] `shouldBe` 1960000
            total ["資産"] `shouldBe` total ["負債", "純資産"]
