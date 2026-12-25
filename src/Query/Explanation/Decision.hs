-- | なぜこの会計処理をしたか（FR-TRC-013・014）
module Query.Explanation.Decision
    ( DecisionExplanation (..)
    , explainDecision
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book (bookDecisions, bookEvidence, bookPolicies)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (PolicyRef)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


-- 判断 -----------------------------------------------------------------------

data DecisionExplanation = DecisionExplanation {
    decisionExplanationId :: Decision.DecisionId
    , decisionExplanationKind :: Decision.DecisionKind
    , decisionExplanationTreatment :: Policy.Treatment
    , decisionExplanationReason :: Decision.DecisionReason
    , decisionExplanationPolicy :: Maybe PolicyRef
    , decisionExplanationPolicyEffectiveFrom :: Maybe Day
    , decisionExplanationSubjects :: [EntityRef]
    , decisionExplanationFacts :: [(Fact.FactId, Integer)]
    -- ^ 根拠にした事実と、その改訂番号
    , decisionExplanationBasisFacts :: [(Text, Text)]
    , decisionExplanationEstimates :: [Decision.EstimateBasis]
    , decisionExplanationCalculation :: Maybe Decision.Calculation
    , decisionExplanationActor :: Actor
    , decisionExplanationDecidedOn :: Day
    , decisionExplanationEffectiveOn :: Day
    , decisionExplanationStatus :: Decision.DecisionStatus
    , decisionExplanationJournals :: [Journal.EntryId]
    , decisionExplanationEvidence :: [Evidence.EvidenceId]
    , decisionExplanationTx :: Maybe TxRef
    , decisionExplanationGaps :: [Gap]
    }
    deriving stock (Eq, Show)


-- | なぜこの会計処理をしたか（FR-TRC-013 の 7 つの問い、FR-TRC-014）。
explainDecision
    :: TraceProjection -> Decision.DecisionId -> Either TraceError DecisionExplanation
explainDecision projection decisionId =
    case Decision.findDecision decisionId (bookDecisions state) of
        Nothing -> Left (UnknownNode (EntityNode (RefDecision decisionId)))
        Just decision ->
            let
                input = Decision.decisionInput decision
                policy = Decision.decisionPolicy decision
                policyVersion =
                    policy >>= \ref -> Policy.findPolicyVersion ref (bookPolicies state)
                journals =
                    [ entry
                    | edge <- edgesTo projection (EntityNode (RefDecision decisionId))
                    , edgeRelation edge == DerivedFrom
                    , EntityNode (RefJournal entry) <- [edgeFrom edge]
                    ]
                evidence =
                    nubOrd $
                        concatMap
                            evidenceOf
                            (RefDecision decisionId : map RefFact (Map.keys (Decision.decisionBasedOn decision)))
            in
                Right
                    DecisionExplanation {
                        decisionExplanationId = decisionId
                        , decisionExplanationKind = Decision.inputKind input
                        , decisionExplanationTreatment = Decision.inputTreatment input
                        , decisionExplanationReason = Decision.decisionReason decision
                        , decisionExplanationPolicy = policy
                        , decisionExplanationPolicyEffectiveFrom =
                            Policy.versionEffectiveFrom <$> policyVersion
                        , decisionExplanationSubjects = toList (Decision.inputSubjects input)
                        , decisionExplanationFacts = Map.toList (Decision.decisionBasedOn decision)
                        , decisionExplanationBasisFacts = Decision.decisionBasisFacts decision
                        , decisionExplanationEstimates = Decision.inputEstimates input
                        , decisionExplanationCalculation = Decision.inputCalculation input
                        , decisionExplanationActor = Decision.inputActor input
                        , decisionExplanationDecidedOn = Decision.inputDecidedOn input
                        , decisionExplanationEffectiveOn = Decision.inputEffectiveOn input
                        , decisionExplanationStatus = Decision.decisionStatus decision
                        , decisionExplanationJournals = journals
                        , decisionExplanationEvidence = evidence
                        , decisionExplanationTx =
                            summaryRecordedIn
                                =<< nodeSummary projection (EntityNode (RefDecision decisionId))
                        , decisionExplanationGaps =
                            maybe [] summaryGaps $
                                nodeSummary projection (EntityNode (RefDecision decisionId))
                        }
    where
        state = projectionState projection
        evidenceOf subject =
            [ Evidence.linkedEvidence link
            | link <- Evidence.findLinksOf subject (bookEvidence state)
            , Evidence.linkStatus link == Evidence.Linked
            ]
