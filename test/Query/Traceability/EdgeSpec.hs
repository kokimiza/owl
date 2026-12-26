-- | 関係の導出・記録 Tx・過去の時点（FR-TRC-002、FR-GRP-010）のテスト。
module Query.Traceability.EdgeSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (TxHeader (..), applyEvent, emptyBookState)
import Domain.Ledger.Journal (LineId (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.ReportBreakdowns (reportBreakdowns)
import Query.Traceability
import Query.Traceability.Fixture
import Query.Traceability.Groups (stateEdges)
import Support.Fixtures (expectJust, expectRight, lastOf)
import Support.History (History (..), closingHistory, richHistory)


spec :: Spec
spec = do
    describe "FR-TRC-002 FR-TRC-003 関係の導出：意味・金額・適用日・記録 Tx を持つ" $ do
        it "derives DerivedFrom, Recognizes, AppliesPolicy, Allocates and Clears with amounts" $ do
            (history, bought, paid) <- scenario
            projection <- projectionOf history
            let
                edges = projectionEdges projection
                relations = Set.fromList (map edgeRelation edges)
            relations
                `shouldSatisfy` \rs ->
                    all
                        (`Set.member` rs)
                        [DerivedFrom, Recognizes, AppliesPolicy, Allocates, Clears, BelongsTo, PostsTo]
            let
                allocates = [e | e <- edges, edgeRelation e == Allocates]
            map edgeAmount allocates `shouldBe` [Just (Money JPY 60000)]
            map edgeEffectiveOn allocates `shouldBe` [Just (fromGregorian 2027 2 28)]
            map edgeFrom allocates `shouldBe` [EntityNode (RefLine (LineId paid 1))]
            map edgeTo allocates `shouldBe` [EntityNode (RefLine (LineId bought 2))]
            -- 記録 Tx が付く（FR-TRC-005・FR-TRC-010）。消込の Tx は最後の Tx
            (clearingTx, _) <- lastOf "the history" (historyTxs history)
            map (fmap txRefId . edgeRecordedIn) allocates
                `shouldBe` [Just (txId clearingTx)]
            all (isJust . edgeRecordedIn) edges `shouldBe` True

        it "every node summary carries its kind, status and recording Tx" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            summary <- maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefJournal bought)))
            summaryKind summary `shouldBe` JournalNode
            summaryStatus summary `shouldBe` NodePosted
            summaryAmount summary `shouldBe` Just (Money JPY 100000)
            summaryDate summary `shouldBe` Just (fromGregorian 2027 2 10)
            summaryRecordedIn summary `shouldSatisfy` isJust

    describe "13.18 FR-TRC-005 関係の記録 Tx と終了 Tx"
        $ it
            "stamps each relation with the first Tx that has it and the first Tx that ended it, however often it is recorded again"
        $ do
            histories <- traverse (fmap historyTxs) [richHistory, closingHistory]
            for_ histories \recorded -> do
                let
                    txs = map (fmap toList) recorded
                    identity e = (edgeRelation e, edgeFrom e, edgeTo e, edgeAmount e, edgeEffectiveOn e)
                    -- 定義：各 Tx の時点の状態だけから作った関係を、記録した順に見る
                    states = drop 1 (scanl (foldl' applyEvent) emptyBookState (map snd txs))
                    seen =
                        Map.fromListWith
                            (flip (<>))
                            [ (identity e, [(txId header, edgeActive e)])
                            | ((header, _), state) <- zip txs states
                            , e <- stateEdges (reportBreakdowns txs) state
                            ]
                    endedAfter = \case
                        (_, True) : later -> listToMaybe [i | (i, False) <- later]
                        _ -> Nothing
                    expected = Map.map (\times -> (fst <$> listToMaybe times, endedAfter times)) seen
                projection <- expectRight "the projection" (projectTrace txs)
                let
                    stamped =
                        Map.fromList
                            [ (identity e, (txRefId <$> edgeRecordedIn e, txRefId <$> edgeEndedIn e))
                            | e <- projectionEdges projection
                            ]
                stamped `shouldBe` expected
                Map.size (Map.filter ((> 1) . length) seen) `shouldSatisfy` (> 0)

    describe "FR-GRP-010 過去時点の関係" $ do
        it "a clearing recorded later is not shown at an earlier Tx, while that Tx's own edges are" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            purchaseTx <- txId . fst <$> expectJust "the second Tx" (listToMaybe (drop 1 (historyTxs history)))
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = RecordedTx purchaseTx
                            }
                        projection
            let
                shownKinds = map summaryKind [s | TraceNode s _ <- flatten tree]
            shownKinds `shouldSatisfy` notElem ClearingNode
            -- その Tx で記録した関係（明細の所属）は示す
            shownKinds `shouldSatisfy` elem JournalNode

        it "a clearing applied later is not shown as of an earlier accounting day" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphDepth = 4
                            , graphAsOf = AccountingDay (fromGregorian 2027 2 27)
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` notElem ClearingNode

    describe "取消・訂正の理由が関係に残る（FR-TRC-005）" $ do
        it "AC-034 reversal and correction edges in the rich history carry their reasons" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                reasons =
                    [ reason
                    | e <- projectionEdges projection
                    , edgeRelation e `elem` [Reverses, Corrects, Supersedes]
                    , Just reason <- [edgeReason e]
                    ]
            reasons `shouldSatisfy` (not . null)
            -- 取消された消込の Allocates は終了理由を持つ
            [e | e <- projectionEdges projection, edgeRelation e == Allocates, not (isActiveEdge e)]
                `shouldSatisfy` all (isJust . edgeEndedReason)
