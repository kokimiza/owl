-- | 1 段の流し読みで作る関係（設計書 6.13.6）：段のノードから出る関係を漏らさず、報告書の寄与はその明細の分だけを作ること。
module Query.Traceability.GroupsSpec (spec) where

import Data.Foldable (toList)
import Data.List (sortOn)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Shared.Ref (EntityRef (..))
import Query.ReportBreakdowns (reportBreakdowns)
import Query.Traceability
import Query.Traceability.Edge (edgeKey)
import Query.Traceability.Fixture
import Query.Traceability.Groups (selectStateEdges, stateEdges)
import Support.History (History (..), closingHistory, richHistory)


spec :: Spec
spec = describe "6.13.6 NFR-PRF-006 段のノードから出る関係" $ do
    states <- runIO (traverse (fmap known) [richHistory, closingHistory, reportedHistory])

    it "finds every relation of the frontier, except the other lines a report line adds up" $
        checkCoverage $
            forAll (elements states) \(breakdowns, state) ->
                forAll (someFrontier breakdowns state) \frontier ->
                    let
                        lines' = Set.fromList [line | EntityNode (RefLine line) <- Set.toList frontier]
                        touches e = edgeFrom e `Set.member` frontier || edgeTo e `Set.member` frontier
                        isOther e = edgeRelation e == ContributesTo && edgeFrom e `Set.notMember` frontier
                        everyEdge = filter touches (stateEdges breakdowns state)
                        ordered = sortOn edgeKey
                    in
                        cover 20 (any ((== ContributesTo) . edgeRelation) everyEdge) "寄与の関係がある"
                            $ cover 10 (all isFigure frontier) "表示行だけの段"
                            $ ordered (filter touches (selectStateEdges breakdowns state frontier (Just lines') (const True)))
                                === ordered (filter (not . isOther) everyEdge)
                                .&&. ordered (selectStateEdges breakdowns state frontier Nothing touches) === ordered everyEdge

    it "builds the contributions of the lines in the frontier only" $ do
        (breakdowns, state) <- known <$> reportedHistory
        let
            contributions = [e | e <- stateEdges breakdowns state, edgeRelation e == ContributesTo]
            contributors = Set.fromList (map edgeFrom contributions)
            built frontier wanted =
                [ edgeFrom e
                | e <- selectStateEdges breakdowns state frontier wanted (const True)
                , edgeRelation e == ContributesTo
                ]
        Set.size contributors `shouldSatisfy` (> 1)
        let
            chosen = Set.take 1 contributors
        Set.fromList (built chosen (Just (Set.fromList [l | EntityNode (RefLine l) <- Set.toList chosen])))
            `shouldBe` chosen
        built (Set.fromList (map edgeTo contributions)) (Just Set.empty) `shouldBe` []

    it "reads only the reports when the frontier has nothing but report lines" $ do
        (breakdowns, state) <- known <$> reportedHistory
        let
            figures = Set.filter isFigure (Set.fromList (map edgeTo (stateEdges breakdowns state)))
            built = selectStateEdges breakdowns state figures (Just Set.empty) (const True)
        Set.size figures `shouldSatisfy` (> 0)
        length built `shouldSatisfy` (> 0)
        [e | e <- built, not (isFigure (edgeFrom e) || isReport (edgeFrom e))] `shouldBe` []
    where
        isFigure ref = nodeKindOf ref == FigureNodeKind
        isReport ref = nodeKindOf ref == ReportNode
        known h = (reportBreakdowns [(header, toList events) | (header, events) <- historyTxs h], historyState h)
        someFrontier breakdowns state = do
            let
                nodes = Map.keys (projectionNodes (projectTraceState state))
                figures = filter isFigure nodes
                contributing = [edgeFrom e | e <- stateEdges breakdowns state, edgeRelation e == ContributesTo]
            Set.fromList
                <$> frequency
                    ( (3, take 4 <$> shuffle nodes)
                        : [(1, take 4 <$> shuffle figures) | not (null figures)]
                            <> [ (2, (<>) <$> (take 2 <$> shuffle contributing) <*> (take 2 <$> shuffle nodes))
                               | not (null contributing)
                               ]
                    )
