-- | 記録の関係：証憑・取込・事実・判断・仕訳
module Query.Traceability.RecordEdges
    ( templateEdges
    , evidenceEdge
    , observationEdges
    , importEdge
    , factEdge
    , decisionEdges
    , journalEdges
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)

import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (functionalMoney, toMoney)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability.Edge
import Query.Traceability.Node
import Query.Traceability.RecordNodes

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.JournalTemplate qualified as JournalTemplate


templateEdges :: JournalTemplate.JournalTemplate -> [Edge]
templateEdges t =
    [ mkEdge PostsTo (TemplateNodeRef (JournalTemplate.journalTemplateId t)) (entity target)
    | target <-
        nubOrd
            [ ref
            | line <- toList (JournalTemplate.jtLines (JournalTemplate.journalTemplateContent t))
            , ref <-
                RefAccount (JournalTemplate.tlAccount line)
                    : [RefSubaccount s | Just s <- [JournalTemplate.tlSubaccount line]]
            ]
    ]


evidenceEdge :: Evidence.EvidenceLink -> Edge
evidenceEdge link =
    ( mkEdge
        EvidencedBy
        (entity (Evidence.linkSubject link))
        (entity (RefEvidence (Evidence.linkedEvidence link)))
    ) {
        edgeEndedReason = case Evidence.linkStatus link of
            Evidence.Unlinked reason -> Just reason
            Evidence.Linked -> Nothing
        , edgeActive = Evidence.linkStatus link == Evidence.Linked
        }


observationEdges :: Ingestion.Observation -> [Edge]
observationEdges o =
    mkEdge
        ObservedFrom
        (entity (RefObservation (Ingestion.observationId o)))
        (entity (RefImport (Ingestion.observationBatch o)))
        : resolutionEdges
    where
        resolutionEdges = case Ingestion.observationResolution o of
            Ingestion.Identified fact _actor reason ->
                [ ( mkEdge
                        Identifies
                        (entity (RefObservation (Ingestion.observationId o)))
                        (entity (RefFact fact))
                  ) {
                    edgeAmount = Just (Ingestion.rowAmount (Ingestion.observationNormalized o))
                    , edgeEffectiveOn = Just (Ingestion.rowDate (Ingestion.observationNormalized o))
                    , edgeReason = Just reason
                    }
                ]
            Ingestion.Duplicate other _ ->
                [ mkEdge
                    DuplicateOf
                    (entity (RefObservation (Ingestion.observationId o)))
                    (entity (RefObservation other))
                ]
            _ -> []


importEdge :: Ingestion.ImportBatch -> Edge
importEdge batch =
    mkEdge
        ObservedFrom
        (entity (RefImport (Ingestion.importId batch)))
        (entity (RefEvidence (Ingestion.batchSource batch)))


factEdge :: Fact.FactLink -> Edge
factEdge link =
    ( mkEdge
        relation
        (entity (RefFact (Fact.factLinkFrom link)))
        (entity (RefFact (Fact.factLinkTo link)))
    ) {
        edgeAmount = Fact.factLinkAmount link
        , edgeEndedReason = case Fact.factLinkStatus link of
            Fact.FactLinkRevokedStatus reason -> Just reason
            Fact.FactLinkActive -> Nothing
        , edgeActive = Fact.factLinkStatus link == Fact.FactLinkActive
        }
    where
        relation = case Fact.factLinkKind link of
            Fact.Settles -> Settles
            Fact.Returns -> Returns
            Fact.Refunds -> Refunds
            Fact.RelatedTo -> RelatedTo
            Fact.Modifies -> Modifies


decisionEdges :: Decision.AccountingDecision -> [Edge]
decisionEdges decision =
    [ (mkEdge relation (entity (RefDecision (Decision.decisionId decision))) (entity subject)) {
        edgeAmount = decisionAmount decision
        , edgeEffectiveOn = Just (Decision.inputEffectiveOn (Decision.decisionInput decision))
        , -- 方針の定型の処理は理由の文を持たない（方針は適用方針の辺、処理は判断の名前に示す）
          edgeReason = case Decision.decisionReason decision of
            Decision.StatedReason reason -> Just reason
            Decision.PolicyRoutine -> Nothing
        , edgeActive = case Decision.decisionStatus decision of
            Decision.Withdrawn _ -> False
            _ -> True
        , edgeEndedReason = case Decision.decisionStatus decision of
            Decision.Withdrawn reason -> Just reason
            _ -> Nothing
        }
    | subject <- toList (Decision.inputSubjects (Decision.decisionInput decision))
    , let
        relation = case Decision.inputKind (Decision.decisionInput decision) of
            Decision.Recognition -> Recognizes
            Decision.NonRecognition -> Recognizes
            Decision.Measurement -> Measures
            Decision.Estimate -> Measures
            _ -> DerivedFrom
    ]
        <> [ ( mkEdge
                AppliesPolicy
                (entity (RefDecision (Decision.decisionId decision)))
                (entity (RefPolicy policy))
             ) {
                edgeEffectiveOn = Just (Decision.inputEffectiveOn (Decision.decisionInput decision))
                }
           | Just policy <- [Decision.decisionPolicy decision]
           ]
        <> [ ( mkEdge
                Supersedes
                (entity (RefDecision successor))
                (entity (RefDecision (Decision.decisionId decision)))
             ) {
                edgeReason = Just reason
                }
           | Decision.Superseded successor reason <- [Decision.decisionStatus decision]
           ]


journalEdges :: Journal.JournalEntry -> [Edge]
journalEdges entry = originEdges <> concatMap lineEdges (Journal.journalLines entry)
    where
        originEdges = case Journal.origin entry of
            Journal.FromDecisions decisions ->
                [derived decision | decision <- toList decisions]
            Journal.Manual _ -> []
            Journal.OpeningBalance _ -> []
            Journal.FromRecurrence _ -> []
            Journal.FromAllocation _ _ -> []
            Journal.FromSchedule _ _ -> []
            Journal.ScheduledReversalOf original ->
                [ (mkEdge TakesBack (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                    edgeEffectiveOn = Just (Journal.accountingDate entry)
                    }
                ]
            Journal.ReversalOf original reason ->
                [ (mkEdge Reverses (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                    edgeEffectiveOn = Just (Journal.accountingDate entry)
                    , edgeReason = Just reason
                    }
                ]
            Journal.CorrectionOf original reason decisions ->
                (mkEdge Corrects (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                    edgeEffectiveOn = Just (Journal.accountingDate entry)
                    , edgeReason = Just reason
                    }
                    : [derived decision | decision <- toList decisions]
            Journal.AdjustmentOf original decisions ->
                (mkEdge Corrects (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                    edgeEffectiveOn = Just (Journal.accountingDate entry)
                    }
                    : [derived decision | decision <- toList decisions]
            where
                derived decision =
                    ( mkEdge
                        DerivedFrom
                        (entity (RefJournal (Journal.entryId entry)))
                        (entity (RefDecision decision))
                    ) {
                        edgeEffectiveOn = Just (Journal.accountingDate entry)
                        }
        lineEdges line =
            let
                lineRef = entity (RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)))
            in
                [ (mkEdge BelongsTo lineRef (entity (RefJournal (Journal.entryId entry)))) {
                    edgeAmount = Just (toMoney (Journal.lineAmount line))
                    , edgeEffectiveOn = Just (Journal.accountingDate entry)
                    }
                , (mkEdge PostsTo lineRef (entity (RefAccount (Journal.lineAccount line)))) {
                    edgeAmount = Just (functionalMoney (Journal.signedAmount line))
                    , edgeEffectiveOn = Just (Journal.accountingDate entry)
                    }
                ]
                    <> [ mkEdge DerivedFrom lineRef (entity (RefResource resource))
                       | Just resource <- [Journal.lineResource line]
                       ]
                    <> [ mkEdge BelongsTo lineRef (entity (RefSubaccount subaccount))
                       | Just subaccount <- [Journal.lineSubaccount line]
                       ]
