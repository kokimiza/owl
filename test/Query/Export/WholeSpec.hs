-- | 追跡情報・帳簿全体の出力（FR-EXP-001・004、設計書 10.4）のテスト。
module Query.Export.WholeSpec (spec) where

import Data.Data (constrFields, toConstr)
import Data.Foldable (traverse_)
import Data.List (sort)
import Data.Maybe (fromMaybe, isJust)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Actor.Registry (PasskeyEvidence (..), mkCredentialId)
import Domain.Book (bookLedger, emptyBookState)
import Domain.Ledger.Journal (entryId, findPostedEntries)
import Domain.Shared.Ref (EntityRef (..))
import Query.Export
import Query.Export.Classification (recordClassification)
import Query.Export.Fixture
import Query.Traceability (NodeRef (..))
import Support.Fixtures (expectJust)
import Support.History (History (..), richHistory)


spec :: Spec
spec = do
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
            -- 辿りは節点と辺からなる文書で、記録の件数を数えない
            documentRows document `shouldBe` Nothing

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
                    wholeNodes <- maybe (fail "no json") (pure . listField "nodes") (documentJson whole)
                    length nodes `shouldSatisfy` (< length wholeNodes)

    describe "FR-EXP-001 帳簿全体の出力" do
        it
            "classifies every field of the book state, so a new aggregate is not exported until it is decided"
            do
                sort (map fst aggregateClassification) `shouldBe` sort (constrFields (toConstr emptyBookState))
        it
            "classifies every record type and field reachable from the exported aggregates, and nothing that is gone"
            do
                (reachable, unwalked) <- reachableFields emptyBookState
                unwalked `shouldBe` []
                Map.size reachable `shouldSatisfy` (> 100)
                reachable `shouldBe` Map.map Map.keysSet recordClassification
        it "withholds a record type that is not classified, and names it as an omission" do
            recordValue (Unlisted "secret")
                `shouldBe` (ValueObject [("withheld", ValueBool True)], Set.singleton OmissionUnclassifiedFields)
        it "withholds passkey signatures and names them as authentication material" do
            credential <- expectJust "credential id" (mkCredentialId "cred")
            let
                (value, omitted) = recordValue (PasskeyEvidence credential "authenticator" "client" "signature")
            omitted `shouldBe` Set.singleton OmissionAuthenticationMaterial
            -- 署名・認証器のデータ・クライアントのデータと、どのパスキーかも出さない
            value `shouldBe` ValueObject []
        it "exports journal, masters, reports, evidence metadata and relations in one document" do
            history <- richHistory
            projection <- projectionOf history
            document <-
                expectRight (allExport emptyExportScope (historyState history) projection)
            json <- maybe (fail "no json") pure (documentJson document)
            textField "kind" json `shouldBe` Just "all"
            field "copy_not_original" json `shouldBe` Just (ValueBool True)
            -- 複数の節からなる文書は、一つの件数で表さない（仕訳の明細の数を「行」と見せない）
            documentRows document `shouldBe` Nothing
            listField "journal" json `shouldSatisfy` (not . null)
            listField "accounts" json `shouldSatisfy` (not . null)
            listField "counterparties" json `shouldSatisfy` (not . null)
            listField "reports" json `shouldSatisfy` (not . null)
            listField "evidence" json `shouldSatisfy` (not . null)
            isJust (field "trace" json) `shouldBe` True
            -- "aggregates" には、出すと決めた欄だけが、欠けずに入る
            let
                aggregates = fromMaybe ValueNull (field "aggregates" json)
                exported =
                    [ fromMaybe key (T.stripSuffix "State" key)
                    | (name, ExportAggregate) <- aggregateClassification
                    , let
                        key = T.pack name
                    ]
                present = case aggregates of
                    ValueObject pairs -> map fst pairs
                    _ -> []
            length exported `shouldSatisfy` (> 25)
            sort present `shouldBe` sort exported
            -- 原本の保存先（封をした所在・保管者）は出さず、欠落として示す
            field "storage" aggregates `shouldBe` Nothing
            codes document `shouldContain` ["storage-locations"]
            codes document `shouldNotContain` ["unclassified-aggregates"]
            codes document `shouldNotContain` ["unclassified-fields"]
            traverse_
                (\key -> (key, isJust (field key aggregates)) `shouldBe` (key, True))
                [ "policy"
                , "fact"
                , "decision"
                , "legalRule"
                , "ingestion"
                , "closing"
                , "tax"
                , "label"
                , "taxpayer"
                , "membership"
                , "transactions"
                ]
            -- 証憑の所在を含む状態は、抜き出した節（所在を除く）だけで出す
            field "evidence" aggregates `shouldBe` Nothing
            -- 記録の欄名は型から取る
            texts "appliedOn" (fromMaybe ValueNull (field "clearing" aggregates)) `shouldSatisfy` (not . null)
            -- 証憑の原本は欠落として明示し、他の集約・記録の内容はもう欠落にしない
            codes document `shouldContain` ["evidence-originals"]
            codes document `shouldContain` ["original-erasure-attestations"]
            codes document `shouldNotContain` ["other-aggregates"]
            codes document `shouldNotContain` ["record-details"]
            -- 文書の全体を評価しても落ちない（鍵のバイト列・文字など、代数的でない欄を含む）
            length (show json) `shouldSatisfy` (> 0)
            -- 構成員の公開鍵は 16 進の文字列で示す
            let
                keys = texts "memberSigningKey" (fromMaybe ValueNull (field "membership" aggregates))
                isHex t = not (T.null t) && even (T.length t) && T.all (`elem` ("0123456789abcdef" :: String)) t
            keys `shouldSatisfy` (not . null)
            keys `shouldSatisfy` all isHex
            -- 証憑の所在（保存先のパス）は出さない
            map (field "location") (listField "evidence" json)
                `shouldBe` replicate (length (listField "evidence" json)) Nothing
