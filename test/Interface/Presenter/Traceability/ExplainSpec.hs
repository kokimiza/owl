{- | 説明系の表示（設計書 11.4、要件定義 17.4〜17.7）。

状態は語で示し、既出ノード・省略・不足を明示すること、文言が言語で切り替わることを確かめる。
-}
module Interface.Presenter.Traceability.ExplainSpec (spec) where

import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (listToMaybe)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book (bookDecisions)
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Traceability.Explain
    ( decisionKindText
    , graphHeadingText
    , traceHeadingText
    , treatmentText
    )
import Interface.Presenter.Traceability.Explain
import Query.Explanation
    ( DecisionExplanation (..)
    , balanceContributions
    , explainBalance
    , explainDecision
    )
import Query.Traceability
import Support.Fixtures (expectJust, expectRight)
import Support.History (History (..), richHistory)

import Domain.Decision qualified as Decision


spec :: Spec
spec = describe "Interface.Presenter.Traceability.Explain" $ do
    it "AC-028 FR-GRP-003 renders the graph tree with relations in Japanese and English" do
        history <- richHistory
        projection <-
            expectRight
                "projection"
                (projectTrace [(header, toList events) | (header, events) <- historyTxs history])
        -- 会計判断から作った仕訳を起点にする（由来の関係を持つ）
        root <-
            expectJust
                "a journal derived from a decision"
                ( find
                    (\edge -> edgeRelation edge == DerivedFrom && nodeKindOf (edgeFrom edge) == JournalNode)
                    (projectionEdges projection)
                )
        tree <- expectRight "tree" (explore (defaultGraphQuery (edgeFrom root)) projection)
        let
            ja = presentTraceTree Japanese (historyState history) (traceHeadingText Japanese) tree
            en = presentTraceTree English (historyState history) (graphHeadingText English) tree
        T.unlines ja `shouldSatisfy` T.isInfixOf "由来と訂正の連鎖"
        T.unlines ja `shouldSatisfy` T.isInfixOf "由来"
        T.unlines en `shouldSatisfy` T.isInfixOf "Accounting graph"
        T.unlines en `shouldSatisfy` T.isInfixOf "derived from"
    it
        "11.7.2 names a decision and its routine reason in the display language, not in recorded English"
        do
            history <- richHistory
            projection <-
                expectRight
                    "projection"
                    (projectTrace [(header, toList events) | (header, events) <- historyTxs history])
            let
                state = historyState history
                routine =
                    [ Decision.decisionId d
                    | d <- Decision.allDecisions (bookDecisions state)
                    , Decision.decisionReason d == Decision.PolicyRoutine
                    ]
            decision <- expectJust "a decision with a routine reason" (listToMaybe routine)
            explanation <- expectRight "the explanation" (explainDecision projection decision)
            tree <-
                expectRight
                    "the tree"
                    (explore (defaultGraphQuery (EntityNode (RefDecision decision))) {graphDepth = 0} projection)
            let
                shown = T.unlines (presentDecisionExplanation Japanese state explanation)
                node = T.unlines (presentTraceTree Japanese state (traceHeadingText Japanese) tree)
                treatment = treatmentText Japanese (decisionExplanationTreatment explanation)
            shown `shouldSatisfy` T.isInfixOf "の定型の処理"
            shown `shouldSatisfy` T.isInfixOf treatment
            shown `shouldNotSatisfy` T.isInfixOf "Routine treatment"
            node `shouldSatisfy` T.isInfixOf (decisionKindText Japanese (decisionExplanationKind explanation))
            node `shouldSatisfy` T.isInfixOf treatment
            node `shouldNotSatisfy` T.isInfixOf (T.show (decisionExplanationKind explanation))
    it "FR-TRC-020 AC-030 renders a balance with contributions and missing grounds" do
        history <- richHistory
        projection <-
            expectRight
                "projection"
                (projectTrace [(header, toList events) | (header, events) <- historyTxs history])
        let
            accounts =
                [ accountId
                | (EntityNode (RefAccount accountId), summary) <-
                    Map.toList (projectionNodes projection)
                , summaryKind summary == AccountNode
                ]
        explanation <-
            expectJust
                "explanation"
                ( find
                    (not . null . balanceContributions)
                    [e | accountId <- accounts, Right e <- [explainBalance projection accountId Nothing]]
                )
        let
            shown = presentBalanceExplanation Japanese (historyState history) explanation
        T.unlines shown `shouldSatisfy` T.isInfixOf "残高"
        T.unlines shown `shouldSatisfy` T.isInfixOf "不足している根拠"
