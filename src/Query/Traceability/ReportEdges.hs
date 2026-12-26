-- | 記録の関係：消込・照合・報告・締め・資産・評価
module Query.Traceability.ReportEdges
    ( clearingEdges
    , reconciliationEdges
    , pairEdge
    , reportEdges
    , closeEdges
    , assetEdges
    , assessmentEdges
    )
where

import Data.Foldable (toList)

import Domain.Shared.Id (LineId)
import Domain.Shared.Money (Money, toMoney)
import Domain.Shared.Ref (EntityRef (..))
import Query.ReportBreakdowns
import Query.TracePart
import Query.Traceability.Edge
import Query.Traceability.Node

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report


clearingEdges :: Clearing.Clearing -> [Edge]
clearingEdges clearing =
    let
        clearingRef = entity (RefClearing (Clearing.clearingId clearing))
        ended = case Clearing.clearingStatus clearing of
            Clearing.Cancelled reason -> Just reason
            Clearing.Active -> Nothing
        stamp edge =
            edge {
                edgeEffectiveOn = Just (Clearing.appliedOn clearing)
                , edgeActive = Clearing.clearingStatus clearing == Clearing.Active
                , edgeEndedReason = ended
                }
    in
        concat
            [ [ stamp
                    ( mkEdge
                        Allocates
                        (entity (RefLine (Clearing.resolution allocation)))
                        (entity (RefLine (Clearing.origination allocation)))
                    ) {
                        edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                        }
              , stamp
                    (mkEdge Clears clearingRef (entity (RefLine (Clearing.origination allocation)))) {
                        edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                        }
              , stamp
                    (mkEdge Clears clearingRef (entity (RefLine (Clearing.resolution allocation)))) {
                        edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                        }
              ]
            | allocation <- Clearing.allocationList clearing
            ]
            <> [ (mkEdge Corrects clearingRef (entity (RefClearing replaced))) {
                    edgeEffectiveOn = Just (Clearing.appliedOn clearing)
                    }
               | Just replaced <- [Clearing.replaces clearing]
               ]


reconciliationEdges :: Reconciliation.Reconciliation -> [Edge]
reconciliationEdges rec =
    [ mkEdge
        Supersedes
        (entity (RefReconciliation successor))
        (entity (RefReconciliation (Reconciliation.reconciliationId rec)))
    | Reconciliation.ReconciliationSupersededStatus successor _ _ <-
        [Reconciliation.reconciliationStatus rec]
    ]
        <> [ mkEdge
                DerivedFrom
                (entity (RefReconciliation (Reconciliation.reconciliationId rec)))
                (entity (RefImport source))
           | source <- Reconciliation.reconciliationSources rec
           ]


pairEdge :: PairedLine -> Edge
pairEdge (PairedLine rec pair amount) =
    ( mkEdge
        ReconcilesWith
        (entity (RefObservation (Reconciliation.pairObservation pair)))
        (entity (RefLine (Reconciliation.pairLine pair)))
    ) {
        edgeAmount = amount
        , edgeReason = case Reconciliation.pairBasis pair of
            Reconciliation.ManuallyPaired reason -> Just reason
            Reconciliation.ViaTrace _ _ -> Nothing
        , edgeActive = case Reconciliation.reconciliationStatus rec of
            Reconciliation.ReconciliationSupersededStatus _ _ _ -> False
            _ -> True
        }


-- | 報告書の関係。寄与は @contributed@ が選ぶ明細の分だけを作る（多くを作ってから捨てない）。
reportEdges
    :: ReportBreakdowns -> ([(LineId, Money)] -> [(LineId, Money)]) -> Report.FinalizedReport -> [Edge]
reportEdges breakdowns contributed report =
    let
        reportRef = entity (RefReport (Report.finalizedId report))
        figures =
            concatMap Report.figureWithDescendants (Report.statementFigures (Report.finalizedStatement report))
    in
        concatMap figureEdges figures
            <> lineageEdges reportRef (Report.reportLineage (Report.finalizedEdition report))
            <> [ mkEdge AppliesPolicy reportRef (entity (RefPolicy policy))
               | policy <- Report.statementPolicies (Report.finalizedStatement report)
               ]
    where
        breakdown = findBreakdown breakdowns (Report.finalizedId report)
        figureEdges figure =
            [ ( mkEdge
                    ContributesTo
                    (entity (RefLine line))
                    (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
              ) {
                edgeAmount = Just amount
                }
            | (line, amount) <- contributed (foldMap (`Report.directContributions` figure) breakdown)
            ]
                <> [ ( mkEdge
                        BelongsTo
                        (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey child)))
                        (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
                     ) {
                        edgeAmount = Just (Report.figureAmount child)
                        }
                   | child <- Report.figureChildren figure
                   ]
                <> [ ( mkEdge
                        DerivedFrom
                        (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
                        (entity (RefDecision decision))
                     ) {
                        edgeAmount = Just amount
                        }
                   | (decision, amount) <- Report.figureEffects figure
                   ]
        lineageEdges reportRef = \case
            Report.Original -> []
            Report.Replaces target reason ->
                [(mkEdge Supersedes reportRef (entity (RefReport target))) {edgeReason = Just reason}]
            Report.Restates target decisions ->
                mkEdge Corrects reportRef (entity (RefReport target))
                    : [mkEdge DerivedFrom reportRef (entity (RefDecision d)) | d <- toList decisions]
            Report.RetrospectivelyApplies target policy decisions ->
                mkEdge Corrects reportRef (entity (RefReport target))
                    : mkEdge AppliesPolicy reportRef (entity (RefPolicy policy))
                    : [mkEdge DerivedFrom reportRef (entity (RefDecision d)) | d <- toList decisions]
            Report.Reclassifies target reason ->
                [(mkEdge Corrects reportRef (entity (RefReport target))) {edgeReason = Just reason}]


closeEdges :: Closing.PeriodClose -> [Edge]
closeEdges close =
    [ mkEdge DerivedFrom (entity (RefClose (Closing.closeId close))) (entity (RefReport report))
    | report <- Closing.closeReports close
    ]
        <> [ mkEdge AppliesPolicy (entity (RefClose (Closing.closeId close))) (entity (RefPolicy policy))
           | policy <- Closing.closePolicies close
           ]


assetEdges :: Asset.EconomicResource -> [Edge]
assetEdges resource =
    [ mkEdge DerivedFrom (entity (RefResource (Asset.resourceId resource))) (entity (RefFact fact))
    | fact <- Asset.acquisitionFacts (Asset.resourceInput resource)
    ]


assessmentEdges :: Assessment.Assessment -> [Edge]
assessmentEdges a =
    [ mkEdge DerivedFrom (entity (RefAssessment (Assessment.assessmentId a))) (entity subject)
    | Assessment.ErrorContent subjects _ _ _ _ _ _ <- [Assessment.assessmentContent a]
    , subject <- toList subjects
    ]
