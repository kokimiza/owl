-- | 起点・方向・範囲・省略（FR-GRP-003〜009）のテスト。
module Query.Traceability.ExplorationSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Traversable (for)
import Test.Hspec

import Data.Set qualified as Set

import Domain.Book (bookLedger)
import Domain.Ledger.Journal (LineId (..), entryId, findPostedEntries)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Query.Traceability.Fixture
import Support.Fixtures (expectRight)
import Support.History (History (..), richHistory)


spec :: Spec
spec = do
    describe "FR-GRP-003 FR-GRP-004 起点と探索方向" $ do
        it "AC-022 AC-023 AC-027 upstream from a journal reaches its decision, fact and policy" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDirection = Upstream}
                        projection
            let
                kinds = map summaryKind [s | TraceNode s _ <- flatten tree]
            kinds `shouldSatisfy` \ks -> all (`elem` ks) [DecisionNode, FactNode, PolicyNode]

        it "downstream from a fact reaches the journal and the clearing" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            factRef <- case [edgeTo e | e <- projectionEdges projection, edgeRelation e == Recognizes] of
                ref : _ -> pure ref
                [] -> fail "no Recognizes edge"
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery factRef) {graphDirection = Downstream, graphDepth = 6} projection
            treeNodes tree `shouldSatisfy` elem (EntityNode (RefJournal bought))
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` elem ClearingNode

        it "FR-TRC-011 shows a shared policy or account but does not walk through it to unrelated records" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                entries = [entryId e | e <- findPostedEntries (bookLedger (historyState history))]
                masters = [PolicyNode, AccountNode, SubaccountNode, CounterpartyNode, OfficeNode, TemplateNode]
                -- 起点以外の共有のマスタの節点と、その子の数
                expandedMasters = \case
                    TraceNode _ children -> concatMap (masterChildren . snd) children
                    _ -> []
                masterChildren = \case
                    node@(TraceNode summary children)
                        | summaryKind summary `elem` masters ->
                            (summaryKind summary, length children) : expandedMasters node
                        | otherwise -> expandedMasters node
                    _ -> []
                trees =
                    [ tree
                    | entry <- entries
                    , Right tree <- [explore (defaultGraphQuery (EntityNode (RefJournal entry))) projection]
                    ]
                reachedMasters = concatMap expandedMasters trees
            trees `shouldSatisfy` (not . null)
            -- 方針と科目は示される（空の集合で成功しない）
            map fst reachedMasters `shouldSatisfy` \kinds -> PolicyNode `elem` kinds && AccountNode `elem` kinds
            [kind | (kind, n) <- reachedMasters, n > 0] `shouldBe` []
        it
            "FR-TRC-011 FR-TRC-024 shows the report lines a journal contributes to, but not the other lines added up there"
            $ do
                history <- reportedHistory
                projection <- projectionOf history
                let
                    entries = [entryId e | e <- findPostedEntries (bookLedger (historyState history))]
                    figures = \case
                        TraceNode summary children ->
                            [ (edgeRelation edge, edgeFrom edge == summaryRef summary)
                            | summaryKind summary == FigureNodeKind
                            , (edge, _) <- children
                            ]
                                <> concatMap (figures . snd) children
                        _ -> []
                trees <- for entries \entry ->
                    expectRight "the trace" (explore (defaultGraphQuery (EntityNode (RefJournal entry))) projection)
                let
                    below = concatMap figures trees
                -- 表示行と、その上の小計・合計の行は示す（空の集合で成功しない）
                below `shouldSatisfy` elem (BelongsTo, True)
                -- 表示行の構成要素（明細・内訳の行）へは下らない
                [relation | (relation, False) <- below] `shouldBe` []
        it "FR-TRC-020 FR-TRC-023 walks from a report line, or a total above it, down to journals" $ do
            history <- reportedHistory
            projection <- projectionOf history
            let
                direct = Set.fromList [edgeTo e | e <- projectionEdges projection, edgeRelation e == ContributesTo]
                totals =
                    Set.fromList
                        [ edgeTo e
                        | e <- projectionEdges projection
                        , edgeRelation e == BelongsTo
                        , edgeFrom e `Set.member` direct
                        , edgeTo e `Set.notMember` direct
                        ]
            Set.size direct `shouldSatisfy` (> 0)
            Set.size totals `shouldSatisfy` (> 0)
            for_ (Set.union direct totals) \figure -> do
                tree <- expectRight "the trace" (explore (defaultGraphQuery figure) projection)
                map summaryKind [s | TraceNode s _ <- flatten tree]
                    `shouldSatisfy` \kinds -> all (`elem` kinds) [LineNode, JournalNode]
        it "a shared master as the root is walked, so the records that use it can be found" $ do
            history <- richHistory
            projection <- projectionOf history
            policy <-
                case [edgeTo e | e <- projectionEdges projection, edgeRelation e == AppliesPolicy] of
                    ref : _ -> pure ref
                    [] -> fail "no AppliesPolicy edge"
            tree <- either (fail . show) pure (explore (defaultGraphQuery policy) projection)
            map summaryKind [s | TraceNode s _ <- flatten tree] `shouldSatisfy` elem DecisionNode

        it "evidence reaches accounting downstream (FR-TRC-024) in the rich history" $ do
            history <- richHistory
            projection <- projectionOf history
            let
                evidenced = [e | e <- projectionEdges projection, edgeRelation e == EvidencedBy]
            evidenced `shouldSatisfy` (not . null)
            -- 関連付けの解除は理由と終了 Tx を残す（FR-TRC-005）
            [e | e <- evidenced, not (isActiveEdge e)]
                `shouldSatisfy` all (\e -> isJust (edgeEndedReason e) && isJust (edgeEndedIn e))

    describe "FR-GRP-007 FR-GRP-009 多対多と省略の明示" $ do
        it "a node reached by two paths is shown once and then as SeenAbove (AC-029)" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 4} projection
            seenAbove tree `shouldSatisfy` (not . null)

        it "relations beyond the per-node limit are truncated with their count" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 1}
                        projection
            truncated tree `shouldSatisfy` any (> 0)

        it "depth zero returns only the root" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = 0} projection
            treeNodes tree `shouldBe` [EntityNode (RefJournal bought)]

    describe "FR-GRP-008 探索範囲の指定" $ do
        it "filters by relation kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefLine (LineId bought 2)))) {
                            graphRelations = Just (Set.singleton BelongsTo)
                            }
                        projection
            map edgeRelation (concatMap (map fst . childrenOf) (flatten tree))
                `shouldSatisfy` all (== BelongsTo)

        it "filters by entity kind" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            tree <-
                either (fail . show) pure $
                    explore
                        (defaultGraphQuery (EntityNode (RefJournal bought))) {
                            graphEntityKinds = Just (Set.singleton DecisionNode)
                            , graphDirection = Upstream
                            }
                        projection
            map summaryKind [s | TraceNode s _ <- flatten tree]
                `shouldSatisfy` all (`elem` [JournalNode, DecisionNode])
