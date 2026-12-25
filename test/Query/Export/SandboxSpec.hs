-- | 仮想帳簿から書き出す文書の印（設計書 6.24.8、MG17）。
module Query.Export.SandboxSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Text qualified as T

import Query.Diff (SemanticDiff (..))
import Query.Export
import Query.Export.Sandbox
import Query.SandboxView
import Support.Fixtures (expectJust, mkId)


view :: SandboxView
view =
    SandboxView {
        viewSandbox = mkId 1
        , viewName = "試算"
        , viewBase = mkId 2
        , viewCreatedAt = UTCTime (fromGregorian 2027 1 1) 0
        , viewTips = [mkId 3]
        , viewRecorded = 4
        , viewAsOf = Nothing
        , viewDiff =
            SemanticDiff {
                diffAdded = []
                , diffMissing = [mkId 3]
                , diffBalances = []
                , diffElements = []
                , diffProfit = Just (100, 250)
                }
        }


document :: Maybe ExportTable -> Maybe ExportValue -> ExportDocument
document table json =
    ExportDocument {
        documentKind = "journal"
        , documentFormat = ExportCsv
        , documentTable = table
        , documentJson = json
        , documentText = Nothing
        , documentRows = Just 0
        , documentOmissions = []
        }


spec :: Spec
spec = describe "Query.Export.Sandbox" do
    it "MG17 行のない CSV も、列の見出しで仮想帳簿・起点・差分・古さが分かる" do
        table <-
            expectJust
                "a table"
                (documentTable (markSandbox view (document (Just (ExportTable ["a"] ["A"] [])) Nothing)))
        tableColumns table `shouldBe` ["a", "sandbox"]
        case tableHeaders table of
            ["A", label] ->
                filter
                    (not . (`T.isInfixOf` label))
                    (["sandbox:試算", "base:", "added-tx:4", "missing-tx:1", "stale"] :: [Text])
                    `shouldBe` []
            other -> expectationFailure (show other)
    it "MG17 どの行にも印が付き、元の値は変わらない" do
        let
            rows = [[ValueText "x"], [ValueInteger 1]]
        table <-
            expectJust
                "a table"
                (documentTable (markSandbox view (document (Just (ExportTable ["a"] ["A"] rows)) Nothing)))
        map (take 1) (tableRows table) `shouldBe` rows
        map length (tableRows table) `shouldBe` [2, 2]
    it "MG17 JSON は sandbox の欄に、名前・起点・古さ・損益の差を持つ" do
        json <-
            expectJust
                "a value"
                (documentJson (markSandbox view (document Nothing (Just (ValueObject [("rows", ValueList [])])))))
        case json of
            ValueObject [("sandbox", ValueObject described), ("rows", ValueList [])] -> do
                lookup "name" described `shouldBe` Just (ValueText "試算")
                lookup "stale" described `shouldBe` Just (ValueBool True)
                lookup "addedTx" described `shouldBe` Just (ValueInteger 4)
                lookup "profit" described
                    `shouldBe` Just (ValueObject [("book", ValueText "100"), ("sandbox", ValueText "250")])
            other -> expectationFailure (show other)
