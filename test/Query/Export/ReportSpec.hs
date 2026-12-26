-- | 財務情報の出力（FR-EXP-003、設計書 10.4）のテスト。
module Query.Export.ReportSpec (spec) where

import Data.Maybe (isJust)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookReports)
import Domain.Reporting (allReports, finalizedId)
import Query.Export
import Query.Export.Fixture
import Query.ReportBreakdowns (noBreakdowns)
import Support.AppFixtures (Scenario (..), scenario)
import Support.History (History (..), richHistory)


spec :: Spec
spec = do
    describe "FR-EXP-003 財務情報の出力" do
        it "exports finalized reports with header metadata and figure rows" do
            history <- richHistory
            let
                state = historyState history
            document <- expectRight (reportExport noBreakdowns ExportJson emptyExportScope Nothing state)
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
            documentRows document `shouldSatisfy` maybe False (> 0)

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
                            (reportExport noBreakdowns ExportCsv emptyExportScope (Just reportId) state)
                    table <- maybe (fail "no table") pure (documentTable csv)
                    tableColumns table
                        `shouldSatisfy` \columns ->
                            all
                                (`elem` columns)
                                ["report_id", "figure_key", "label", "amount_minor", "currency"]
                    documentRows csv `shouldSatisfy` maybe False (> 0)
                    codes csv `shouldContain` ["figure-contributions"]
                    text <-
                        expectRight
                            (reportExport noBreakdowns ExportText emptyExportScope (Just reportId) state)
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
                    reportExport noBreakdowns ExportCsv past (Just (finalizedId finalized)) state
                        `shouldBe` Left (ReportNotInScope (finalizedId finalized))
                    reportExport noBreakdowns ExportCsv past Nothing state
                        `shouldBe` Left NoFinalizedReport

        it "reports no finalized report instead of an empty file" do
            sc <- scenario
            reportExport noBreakdowns ExportCsv emptyExportScope Nothing (scState sc)
                `shouldBe` Left NoFinalizedReport
