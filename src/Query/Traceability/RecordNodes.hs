-- | 記録のノード：証憑・取込・事実・方針・判断・仕訳
module Query.Traceability.RecordNodes
    ( flattenFigures
    , decisionAmount
    , confirmed
    , evidenceNode
    , successorNode
    , observationNode
    , factNode
    , policyNode
    , decisionNode
    , journalNodes
    , importNode
    )
where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)

import Domain.Shared.Id (LineId (..), displayPolicyRef)
import Domain.Shared.Money (Currency (JPY), Money (..), functionalMoney, minor, toMoney)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability.Node
import Query.Traceability.RecordGaps
import Query.Traceability.Summary

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy
import Domain.Reporting qualified as Report


flattenFigures :: [Report.Figure] -> [Report.Figure]
flattenFigures = concatMap (\f -> f : flattenFigures (Report.figureChildren f))


decisionAmount :: Decision.AccountingDecision -> Maybe Money
decisionAmount decision =
    case Decision.inputCalculation (Decision.decisionInput decision) of
        Just calculation -> Just (Decision.calculationResult calculation)
        Nothing -> case Decision.decisionOutcome decision of
            Decision.Postings postings _ ->
                Just
                    ( Money
                        JPY
                        ( sum
                            [ minor (toMoney (Journal.liAmount line))
                            | line <- toList postings
                            , Journal.liSide line == Account.Debit
                            ]
                        )
                    )
            Decision.NoPosting _ -> Nothing


-- | 利用者が確かめた値だけを示す（読み取っただけの値を記録の値として見せない）
confirmed :: (Evidence.DocumentFields -> Maybe a) -> Evidence.Evidence -> Maybe a
confirmed field e = case Evidence.readField field e of
    Evidence.ConfirmedValue v -> Just v
    _ -> Nothing


evidenceNode :: Evidence.Evidence -> NodeSummary
evidenceNode e =
    summarize
        (entity (RefEvidence (Evidence.evidenceId e)))
        ( fromMaybe
            (nodeLabel (entity (RefEvidence (Evidence.evidenceId e))))
            (Evidence.evidenceNote e <|> confirmed Evidence.dfCounterpartyName e)
        )
        (confirmed Evidence.dfAmount e)
        (confirmed Evidence.dfTransactionDate e)
        ( case Evidence.evidenceStatus e of
            Evidence.Current -> NodeActive
            Evidence.Superseded successor reason ->
                NodeSuperseded (entity (RefEvidence successor)) (Just reason)
            Evidence.Withdrawn reason -> NodeWithdrawn reason
        )
        []


successorNode :: Evidence.EvidenceId -> NodeSummary
successorNode successor =
    let
        ref = entity (RefEvidence successor)
    in
        summarize ref (nodeLabel ref) Nothing Nothing NodeActive []


observationNode :: Ingestion.Observation -> NodeSummary
observationNode o =
    summarize
        (entity (RefObservation (Ingestion.observationId o)))
        (Ingestion.rowDescription (Ingestion.observationNormalized o))
        (Just (Ingestion.rowAmount (Ingestion.observationNormalized o)))
        (Just (Ingestion.rowDate (Ingestion.observationNormalized o)))
        NodeActive
        []


factNode :: Fact.BusinessEvent -> NodeSummary
factNode f =
    summarize
        (entity (RefFact (Fact.factId f)))
        (Fact.description (Fact.revisionContent (Fact.currentRevision f)))
        (Just (Fact.amount (Fact.revisionContent (Fact.currentRevision f))))
        (Just (Fact.occurredOn (Fact.dates (Fact.revisionContent (Fact.currentRevision f)))))
        ( case Fact.factStatus f of
            Fact.Draft -> NodeDraft
            Fact.Confirmed -> NodeActive
            Fact.Retracted reason _ -> NodeRetracted reason
        )
        []


policyNode :: Policy.PolicyVersion -> NodeSummary
policyNode v =
    summarize
        (entity (RefPolicy (Policy.versionRef v)))
        (displayPolicyRef (Policy.versionRef v))
        Nothing
        (Just (Policy.versionEffectiveFrom v))
        NodeActive
        []


decisionNode :: Decision.AccountingDecision -> NodeSummary
decisionNode d =
    labelled
        (entity (RefDecision (Decision.decisionId d)))
        (DecisionLabel (Decision.inputKind input) (Decision.inputTreatment input))
        (decisionAmount d)
        (Just (Decision.inputEffectiveOn input))
        ( case Decision.decisionStatus d of
            Decision.Proposed -> NodeDraft
            Decision.Confirmed -> NodeActive
            Decision.Superseded successor reason ->
                NodeSuperseded (entity (RefDecision successor)) (Just reason)
            Decision.Withdrawn reason -> NodeWithdrawn reason
        )
        (decisionGaps d)
    where
        input = Decision.decisionInput d


journalNodes :: Journal.JournalEntry -> [NodeSummary]
journalNodes e =
    summarize
        (entity (RefJournal (Journal.entryId e)))
        (Journal.description e)
        (Just (functionalMoney (Journal.debitTotal e)))
        (Just (Journal.accountingDate e))
        ( case Journal.entryStatus e of
            Journal.Draft -> NodeDraft
            Journal.Posted -> NodePosted
        )
        (originGaps (Journal.origin e))
        : [ summarize
                (entity (RefLine (LineId (Journal.entryId e) (Journal.lineNo line))))
                (Journal.description e)
                (Just (functionalMoney (Journal.signedAmount line)))
                (Just (Journal.accountingDate e))
                ( case Journal.entryStatus e of
                    Journal.Draft -> NodeDraft
                    Journal.Posted -> NodePosted
                )
                []
          | line <- Journal.journalLines e
          ]


importNode :: Ingestion.ImportBatch -> NodeSummary
importNode b =
    summarize
        (entity (RefImport (Ingestion.importId b)))
        (nodeLabel (entity (RefImport (Ingestion.importId b))))
        Nothing
        Nothing
        NodeActive
        []
