-- | イベントが書き換える範囲（eyrie の設計書 3.7・8.4）。
module Domain.Book.Step.CellOf (cellOf) where

import Data.List.NonEmpty (NonEmpty (..))

import Domain.AgentActor (AgentEvent (..))
import Domain.Assessment (AssessmentEvent (..))
import Domain.Asset (AssetEvent (..))
import Domain.Book.Account (AccountEvent (..))
import Domain.Book.Settings (BookEvent (..), BookSetting (..))
import Domain.Book.Step.Cell
import Domain.Closing (ClosingEvent (..))
import Domain.Contract (ContractEvent (..))
import Domain.Contract.Settlement (Settlement (..))
import Domain.Deadline (DeadlineEvent (..))
import Domain.Decision (DecisionEvent (..))
import Domain.EntityLifecycle
    ( ClosureInput (..)
    , FiscalYearChangeInput (..)
    , GoingConcernAssessmentInput (..)
    , LifecycleEvent (..)
    )
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceEvent (..), evidenceId)
import Domain.Fact (FactEvent (..))
import Domain.Ingestion (IngestionEvent (..), importId)
import Domain.Ledger.Journal (JournalEvent (..), entryId)
import Domain.Management
    ( AllocationVersion (..)
    , DimensionValue (..)
    , ManagementEvent (..)
    , TagReassignment (..)
    )
import Domain.Master.Counterparty (CounterpartyEvent (..))
import Domain.Master.JournalTemplate (JournalTemplateEvent (..))
import Domain.Master.Office (OfficeEvent (..))
import Domain.Policy (PolicyEvent (..))
import Domain.Preservation (PreservationEvent (..))
import Domain.ProductionProject (ProductionProjectEvent (..))
import Domain.Reconciliation (ReconciliationEvent (..), justificationTarget, pairObservation)
import Domain.Reporting (ReportEvent (..))
import Domain.Royalty (RoyaltyEvent (..), estimatePeriod, reportPeriod)
import Domain.Shared.Id (LineId (..))
import Domain.Tax (TaxEvent (..))
import Domain.TaxReturn (TaxReturnEvent (..), TaxReturnInput (..))
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodMethod (..), TaxpayerEvent (..))


-- | 前の値を消す書き換えなら、その範囲。加えるだけの記録にはない。
cellOf :: DomainEvent -> Maybe Cell
cellOf = \case
    BookEvent event -> case event of
        BookCreated _ -> Nothing
        BookSettingChanged _ new _ -> Just (SettingCell (kindOf new))
    AccountEvent event -> case event of
        AccountAdded _ -> Nothing
        SubaccountAdded _ _ -> Nothing
        AccountRenamed i _ _ _ -> Just (AccountCell i)
        AccountMoved i _ _ -> Just (AccountCell i)
        AccountDeactivated i _ -> Just (AccountCell i)
        AccountReactivated i _ -> Just (AccountCell i)
        SubaccountRequirementChanged i _ _ -> Just (AccountCell i)
        AxisRequirementSet i _ _ _ -> Just (AccountCell i)
        SubaccountChanged i s _ _ _ -> Just (SubaccountCell i s)
        SubaccountDeactivated i s _ -> Just (SubaccountCell i s)
        SubaccountReactivated i s _ -> Just (SubaccountCell i s)
    JournalEvent event -> case event of
        JournalDrafted e -> Just (EntryCell (entryId e))
        JournalDraftEdited e -> Just (EntryCell (entryId e))
        JournalDraftDiscarded i -> Just (EntryCell i)
        JournalPosted i _ -> Just (PostingCell i)
        EntriesDistinguished a (b :| []) _ -> Just (DistinctionCell (min a b) (max a b))
        EntriesDistinguished {} -> Nothing
    CounterpartyEvent event -> case event of
        CounterpartyRegistered _ _ -> Nothing
        CounterpartyChanged i _ _ -> Just (CounterpartyCell i)
        CounterpartyDeactivated i _ -> Just (CounterpartyCell i)
        CounterpartyReactivated i _ -> Just (CounterpartyCell i)
    OfficeEvent event -> case event of
        OfficeRegistered {} -> Nothing
        OfficeChanged i _ _ -> Just (OfficeCell i)
        PrimaryOfficeChanged {} -> Just PrimaryOfficeCell
        OfficeClosed i _ _ -> Just (OfficeCell i)
    JournalTemplateEvent event -> case event of
        JournalTemplateRegistered _ _ -> Nothing
        JournalTemplateChanged i _ _ -> Just (JournalTemplateCell i)
        JournalTemplateDeactivated i _ -> Just (JournalTemplateCell i)
        JournalTemplateReactivated i _ -> Just (JournalTemplateCell i)
    ManagementEvent event -> case event of
        DimensionRegistered _ _ -> Nothing
        DimensionValueAdded _ _ -> Nothing
        DimensionValueChanged i value _ -> Just (DimensionValueCell i (valueId value))
        DimensionDeactivated i _ -> Just (DimensionCell i)
        DepartmentRegistered _ _ -> Nothing
        DepartmentClosed i _ _ -> Just (DepartmentCell i)
        HierarchyVersionAdopted _ -> Just HierarchyCell
        RecurringRegistered _ _ -> Nothing
        RecurringAmountChanged i from _ _ -> Just (RecurringAmountCell i from)
        RecurringStopped i _ _ -> Just (RecurringStopCell i)
        LineTagsReassigned change -> Just (LineTagCell (LineId (tagEntry change) (tagLine change)))
        ReversalWithdrawn i _ -> Just (ReversalPlanCell i)
        BudgetEditionRecorded i _ _ -> Just (BudgetCell i)
        AllocationVersionAdopted i version -> Just (AllocationCell i (avEffectiveFrom version))
    ClosingEvent event -> case event of
        PeriodClosed _ -> Nothing
        FiscalYearClosed _ -> Nothing
        PeriodReopened i _ -> Just (CloseCell i)
        FiscalYearReopened i _ -> Just (CloseCell i)
    PolicyEvent (PolicyVersionAdopted _) -> Just PolicyCell
    DecisionEvent event -> case event of
        DecisionProposed _ -> Nothing
        DecisionConfirmed i -> Just (DecisionCell i)
        DecisionProposalWithdrawn i _ -> Just (DecisionCell i)
        DecisionSuperseded i _ _ -> Just (DecisionCell i)
    AssessmentEvent event -> case event of
        AssessmentProposed _ -> Nothing
        AssessmentConfirmed i _ -> Just (AssessmentCell i)
        AssessmentWithdrawn i _ -> Just (AssessmentCell i)
        AssessmentSuperseded i _ _ -> Just (AssessmentCell i)
    FactEvent event -> case event of
        FactRecorded _ -> Nothing
        DraftFactEdited i _ -> Just (FactCell i)
        DraftFactDiscarded i -> Just (FactCell i)
        FactConfirmed i -> Just (FactCell i)
        FactRevised i _ -> Just (FactCell i)
        FactRetracted i _ _ -> Just (FactCell i)
        FactsLinked _ -> Nothing
        FactLinkRevoked i _ -> Just (FactLinkCell i)
    EvidenceEvent event -> case event of
        EvidenceAcquired e -> Just (AcquisitionCell (evidenceId e))
        DocumentFieldsExtracted i _ -> Just (ExtractedFieldsCell i)
        DocumentFieldsConfirmed i _ -> Just (ConfirmedFieldsCell i)
        EvidenceSuperseded i _ _ -> Just (EvidenceStatusCell i)
        EvidenceWithdrawn i _ -> Just (EvidenceStatusCell i)
        EvidenceLinked _ -> Nothing
        EvidenceUnlinked i _ -> Just (EvidenceLinkCell i)
        EvidenceWaived _ -> Nothing
        EvidenceWaiverRevoked i _ -> Just (EvidenceLinkCell i)
        EvidenceCounterpartyChanged i _ _ -> Just (EvidenceCounterpartyCell i)
    PreservationEvent event -> case event of
        EvidenceClassified e _ -> Just (ClassificationCell e)
        ObligationEstablished _ -> Nothing
        RetentionRecalculated i _ -> Just (ObligationCell i)
        ObligationReleased i _ _ _ -> Just (ObligationCell i)
        PracticeDeclared period _ -> Just (PracticeCell period)
        InspectionExported {} -> Nothing
        PreservationRecorded _ -> Nothing
        ComplianceAssessed _ -> Nothing
    IngestionEvent event -> case event of
        ImportProfileDefined ref _ -> Just (ProfileCell ref)
        StatementImported batch _ -> Just (ImportCell (importId batch))
        ObservationIdentified i _ _ _ -> Just (ObservationCell i)
        MatchCandidateRejected i fact _ -> Just (RejectionCell i fact)
        ObservationMarkedDuplicate i _ _ -> Just (ObservationCell i)
        ObservationIgnored i _ -> Just (ObservationCell i)
        ObservationUnresolved i _ -> Just (ObservationCell i)
    ReconciliationEvent event -> case event of
        ReconciliationStarted _ -> Nothing
        ItemsPaired i pair -> Just (PairCell i (pairObservation pair))
        ItemsUnpaired i obs _ -> Just (PairCell i obs)
        DifferenceJustified i difference -> Just (JustificationCell i (justificationTarget difference))
        ReconciliationConfirmed i _ _ -> Just (ReconciliationCell i)
    AssetEvent event -> case event of
        ResourceMadeAvailable i _ _ -> Just (AvailabilityCell i)
        -- 評価・見積り・処分は、一緒に記録する判断の範囲で確かめる
        ResourceRegistered _ -> Nothing
        AssetValuationEstablished _ -> Nothing
        AssetEstimateRevised _ _ -> Nothing
        AssetDisposed _ _ -> Nothing
    ContractEvent event -> case event of
        ContractRegistered _ _ -> Nothing
        ContractChanged i _ _ -> Just (ContractCell i)
        ContractTerminated i _ _ -> Just (ContractEndCell i)
        ContractEvidenceLinked i evidence _ -> Just (ContractEvidenceCell i evidence)
        ContractEvidenceUnlinked i evidence _ -> Just (ContractEvidenceCell i evidence)
        ContractTermsAgreed i _ -> Just (ContractTermsCell i)
        ContractTermsAmended i _ _ _ -> Just (ContractTermsCell i)
        PrepaymentAgreed i _ _ _ -> Just (ContractTermsCell i)
        CounterpartyScheduleStated i _ _ -> Just (ContractTermsCell i)
        CounterpartyScheduleWithdrawn i _ _ -> Just (ContractTermsCell i)
        SettlementAssigned i s -> Just (SettlementCell i (settledLine s) (settledBy s))
        SettlementWithdrawn i key entry _ -> Just (SettlementCell i key entry)
        AmountApportioned i n _ -> Just (ApportionmentCell i n)
        ApportionmentEnded i n _ _ _ -> Just (ApportionmentCell i n)
        ApportionmentCancelled i n _ -> Just (ApportionmentCell i n)
    DeadlineEvent event -> case event of
        DeadlineCompleted key _ _ -> Just (DeadlineCell key)
        DeadlineReopened key _ -> Just (DeadlineCell key)
    TaxpayerEvent event -> case event of
        TaxpayerRegistered _ _ -> Nothing
        PeriodProfileRecorded p -> Just (TaxProfileCell (profilePeriod p))
        PeriodProfileCorrected p _ -> Just (TaxProfileCell (profilePeriod p))
        ConsumptionTaxMethodSelected m -> Just (TaxMethodCell (methodPeriod m))
    TaxEvent event -> case event of
        TaxAssessed _ -> Nothing
        TaxReassessed _ previous _ -> Just (TaxAssessmentCell previous)
        RegistrationChecked _ -> Nothing
    TaxReturnEvent event -> Just case event of
        TaxReturnRecorded _ input
            | Just original <- returnAmends input -> ReturnAmendmentCell original
            | otherwise -> InitialReturnCell (returnTax input) (returnPeriod input)
        -- 訂正と取下げが並ぶと、訂正の元がなくなる
        TaxReturnWithdrawn i _ -> ReturnAmendmentCell i
    ReportEvent event -> case event of
        -- 交付は加えるだけで、書き換えない
        ReportFinalized _ -> Nothing
        ReportApproved i _ -> Just (ReportApprovalCell i)
        ReportIssued _ _ -> Nothing
    ProductionProjectEvent event -> case event of
        ProductionProjectRegistered _ _ -> Nothing
        ProductionCostRecorded _ _ -> Nothing
        ProductionProjectCompleted i _ -> Just (ProductionOutcomeCell i)
        ProductionProjectReleased i _ -> Just (ProductionOutcomeCell i)
        ProductionProjectAbandoned i _ _ -> Just (ProductionOutcomeCell i)
    RoyaltyEvent event -> Just case event of
        RoyaltyEstimateRecorded _ input -> RoyaltyEstimateCell (estimatePeriod input)
        RoyaltyReportRecorded _ input -> RoyaltyReportCell (reportPeriod input)
    LifecycleEvent event -> Just case event of
        FiscalYearChangeRecorded _ input -> FiscalYearChangeCell (changeFiscalYear input)
        ClosureRecorded _ input -> ClosureCell (closureKind input)
        GoingConcernAssessmentRecorded _ input -> GoingConcernCell (assessmentPeriodLabel input)
    AgentEvent event -> case event of
        AgentRegistered _ _ -> Nothing
        -- 停止と失効は、理由が違っても両方を残し、厳しい方の効き目にする
        AgentSuspendedEvent _ _ -> Nothing
        AgentRevokedEvent _ _ -> Nothing
        AgentDrafted {} -> Nothing
        AgentDraftApproved i _ _ -> Just (AgentDraftCell i)
        AgentDraftRejected i _ _ -> Just (AgentDraftCell i)
    _ -> Nothing


kindOf :: BookSetting -> SettingKind
kindOf = \case
    RenameBook _ -> NameSetting
    ChangeEntity _ -> EntitySetting
    ChangeCurrency _ -> CurrencySetting
    ChangeTimeZone _ -> TimeZoneSetting
