-- | Tx のイベントが変えた部分と記録
module Query.TracePart.Change
    ( changesOf
    , partsChangedBy
    )
where

import Data.Foldable (toList)
import Data.Set (Set)

import Data.Set qualified as Set

import Domain.Book (BookState, bookLedger)
import Domain.Event (DomainEvent (..))
import Query.TracePart.Scope

import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report


{- | Tx のイベントが変えた状態の部分と、その中で変わったものの範囲（@after@ は Tx を反映した後の状態）。
イベントは、それぞれ識別子の示すものだけを変える。取消・訂正の確定は、元の仕訳も変える（'Journal.applyEvent'）。
-}
changesOf :: BookState -> [DomainEvent] -> (Set Part, ItemScope)
changesOf after events =
    ( foldMap partsChangedBy events
    , ItemScope {
        scopeEntries = only [i | JournalEvent e <- events, i <- entriesOf e]
        , scopeFacts = only [i | FactEvent e <- events, i <- factsOf e]
        , scopeFactLinks = only [i | FactEvent e <- events, i <- linksOf e]
        , scopeDecisions = only [i | DecisionEvent e <- events, i <- decisionsOf e]
        , scopeReconciliations =
            Set.fromList . concat <$> traverse reconciliationsOf [e | ReconciliationEvent e <- events]
        , scopeEvidence = only [i | EvidenceEvent e <- events, i <- evidenceOf e]
        , scopeEvidenceLinks = only [i | EvidenceEvent e <- events, i <- evidenceLinksOf e]
        , scopeImports =
            only [Ingestion.importId batch | IngestionEvent (Ingestion.StatementImported batch _) <- events]
        , scopeObservations = only [i | IngestionEvent e <- events, i <- observationsOf e]
        , scopePolicies = only [Policy.versionRef v | PolicyEvent (Policy.PolicyVersionAdopted v) <- events]
        , scopeClearings = only [clearingOf e | ClearingEvent e <- events]
        , scopeReports = only [reportOf e | ReportEvent e <- events]
        , scopeResources = only [i | AssetEvent e <- events, i <- resourcesOf e]
        , -- 確定した報告書の寄与は、すべて新しい
          scopeContributors = Nothing
        }
    )
    where
        only :: Ord k => [k] -> Maybe (Set k)
        only = Just . Set.fromList
        entriesOf = \case
            Journal.JournalDrafted e -> [Journal.entryId e]
            Journal.JournalDraftEdited e -> [Journal.entryId e]
            Journal.JournalDraftDiscarded i -> [i]
            Journal.JournalPosted i _ -> i : original i
            Journal.EntriesDistinguished i others _ -> i : toList others
        original i = case Journal.origin <$> Journal.findEntry i (bookLedger after) of
            Just (Journal.ReversalOf target _) -> [target]
            Just (Journal.ScheduledReversalOf target) -> [target]
            Just (Journal.CorrectionOf target _ _) -> [target]
            Just (Journal.AdjustmentOf _ _) -> []
            Just (Journal.FromDecisions _) -> []
            Just (Journal.Manual _) -> []
            Just (Journal.OpeningBalance _) -> []
            Just (Journal.FromRecurrence _) -> []
            Just (Journal.FromAllocation _ _) -> []
            Just (Journal.FromSchedule _ _) -> []
            Nothing -> []
        factsOf = \case
            Fact.FactRecorded f -> [Fact.factId f]
            Fact.DraftFactEdited i _ -> [i]
            Fact.DraftFactDiscarded i -> [i]
            Fact.FactConfirmed i -> [i]
            Fact.FactRevised i _ -> [i]
            Fact.FactRetracted i _ _ -> [i]
            Fact.FactsLinked _ -> []
            Fact.FactLinkRevoked _ _ -> []
        linksOf = \case
            Fact.FactsLinked link -> [Fact.factLinkId link]
            Fact.FactLinkRevoked i _ -> [i]
            _ -> []
        reconciliationsOf = \case
            Reconciliation.ItemsPaired i _ -> Just [i]
            Reconciliation.ItemsUnpaired i _ _ -> Just [i]
            Reconciliation.DifferenceJustified i _ -> Just [i]
            Reconciliation.ReconciliationStarted _ -> Nothing
            Reconciliation.ReconciliationConfirmed {} -> Nothing
        decisionsOf = \case
            Decision.DecisionProposed d -> [Decision.decisionId d]
            Decision.DecisionConfirmed i -> [i]
            Decision.DecisionProposalWithdrawn i _ -> [i]
            Decision.DecisionSuperseded i successor _ -> [i, successor]
        -- 差し替えの先がまだ登録されていないことがあるので、元の証憑のノードが先のノードも作る（'stateNodeGroups'）
        evidenceOf = \case
            Evidence.EvidenceAcquired e -> [Evidence.evidenceId e]
            Evidence.DocumentFieldsExtracted i _ -> [i]
            Evidence.DocumentFieldsConfirmed i _ -> [i]
            Evidence.EvidenceSuperseded i _ _ -> [i]
            Evidence.EvidenceWithdrawn i _ -> [i]
            Evidence.EvidenceCounterpartyChanged i _ _ -> [i]
            Evidence.EvidenceLinked _ -> []
            Evidence.EvidenceUnlinked _ _ -> []
            Evidence.EvidenceWaived _ -> []
            Evidence.EvidenceWaiverRevoked _ _ -> []
        evidenceLinksOf = \case
            Evidence.EvidenceLinked link -> [Evidence.linkId link]
            Evidence.EvidenceUnlinked i _ -> [i]
            _ -> []
        observationsOf = \case
            Ingestion.ImportProfileDefined _ _ -> []
            Ingestion.StatementImported _ observations -> map Ingestion.observationId observations
            Ingestion.ObservationIdentified i _ _ _ -> [i]
            Ingestion.MatchCandidateRejected i _ _ -> [i]
            Ingestion.ObservationMarkedDuplicate i _ _ -> [i]
            Ingestion.ObservationIgnored i _ -> [i]
            Ingestion.ObservationUnresolved i _ -> [i]
        clearingOf = \case
            Clearing.ClearingRecorded c -> Clearing.clearingId c
            Clearing.ClearingCancelled i _ -> i
        reportOf = \case
            Report.ReportFinalized saved -> Report.finalizedId saved
            Report.ReportApproved i _ -> i
            Report.ReportIssued i _ -> i
        -- 評価（見積り・処分）は、資産のグループが読まない（資産そのものは変わらない）
        resourcesOf = \case
            Asset.ResourceRegistered resource -> [Asset.resourceId resource]
            Asset.ResourceMadeAvailable i _ _ -> [i]
            Asset.AssetValuationEstablished _ -> []
            Asset.AssetEstimateRevised _ _ -> []
            Asset.AssetDisposed _ _ -> []


{- | イベントが変える状態の部分。どのグループも読まない文脈は何も変えないので、何も作り直さない。
文脈が増えたら、どちらかをここで決める（既定の分岐を置かない）。
-}
partsChangedBy :: DomainEvent -> Set Part
partsChangedBy = \case
    EvidenceEvent _ -> Set.singleton PartEvidence
    IngestionEvent _ -> Set.singleton PartIngestion
    FactEvent _ -> Set.singleton PartFacts
    PolicyEvent _ -> Set.singleton PartPolicies
    DecisionEvent _ -> Set.singleton PartDecisions
    JournalEvent _ -> Set.singleton PartLedger
    ClearingEvent _ -> Set.singleton PartClearing
    ReconciliationEvent _ -> Set.singleton PartReconciliation
    ReportEvent _ -> Set.singleton PartReports
    ClosingEvent _ -> Set.singleton PartClosings
    AssetEvent _ -> Set.singleton PartAssets
    AssessmentEvent _ -> Set.singleton PartAssessments
    AccountEvent _ -> Set.singleton PartChart
    OfficeEvent _ -> Set.singleton PartOffices
    CounterpartyEvent _ -> Set.singleton PartCounterparties
    JournalTemplateEvent _ -> Set.singleton PartTemplates
    PeriodEvent _ -> Set.empty
    BookEvent _ -> Set.empty
    LegalRuleEvent _ -> Set.empty
    ContractEvent _ -> Set.empty
    DeadlineEvent _ -> Set.empty
    TaxpayerEvent _ -> Set.empty
    PreservationEvent _ -> Set.empty
    StorageEvent _ -> Set.empty
    TaxEvent _ -> Set.empty
    RedactionEvent _ -> Set.empty
    MembershipEvent _ -> Set.empty
    ActorEvent _ -> Set.empty
    ManagementEvent _ -> Set.empty
    AgentEvent _ -> Set.empty
    TaxReturnEvent _ -> Set.empty
    ProductionProjectEvent _ -> Set.empty
    RoyaltyEvent _ -> Set.empty
    LabelEvent _ -> Set.empty
    LifecycleEvent _ -> Set.empty
