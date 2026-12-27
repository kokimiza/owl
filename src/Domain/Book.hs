-- | 帳簿上の各集約を使うコマンドの判断（設計書 4.3、6.1）。状態・再生・文脈・報告は子モジュールに置く。
module Domain.Book
    ( module Domain.Book.Settings
    , module Domain.Book.State
    , module Domain.Book.Replay
    , module Domain.Book.Command
    , preservationContext
    , CheckInputs (..)
    , emptyCheckInputs
    , readiness
    , checkBook
    , finalizeBookReport
    , TxLink (..)
    , txParents
    , TxHeader (..)
    , Lineage (..)
    , isDiverged
    , LineageError (..)
    , linearize
    , excludedTxs
    , decide
    , decideReceived
    )
where

import Data.Bifunctor (bimap, first)
import Data.Foldable (toList)
import Data.Maybe (isJust)

import Domain.Book.Command
import Domain.Book.Context
import Domain.Book.Creation
import Domain.Book.Effect
import Domain.Book.Readiness (CheckInputs (..), emptyCheckInputs)
import Domain.Book.References
import Domain.Book.Replay
import Domain.Book.Reporting
import Domain.Book.Settings hiding (applyEvent)
import Domain.Book.State hiding (hasAnyTransaction, hasTransaction, recordTransaction)
import Domain.Book.Transaction
import Domain.Event
import Domain.Shared.Ref (EntityRef (..))

import Domain.Actor qualified as Actor
import Domain.AgentActor qualified as AgentActor
import Domain.Assessment qualified as A
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Book.State qualified as State
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
import Domain.Contract.SettlementService qualified as SettlementService
import Domain.Correction qualified as Correction
import Domain.Deadline qualified as Deadline
import Domain.Decision qualified as Decision
import Domain.EntityLifecycle qualified as Lifecycle
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Label qualified as Label
import Domain.Ledger.Journal qualified as Journal
import Domain.LegalRule qualified as LegalRule
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Membership qualified as Membership
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.ProductionProject qualified as ProductionProject
import Domain.Reconciliation qualified as Reconciliation
import Domain.Redaction qualified as Redaction
import Domain.Reporting qualified as Report
import Domain.Royalty qualified as Royalty
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.TaxReturn qualified as TaxReturn
import Domain.Taxpayer qualified as Taxpayer


decide :: BookCommand -> BookState -> Either [BookError] [DomainEvent]
decide = decideOn Journal.Recording


-- | 受け取った記録の判断。並行した設定の変更を、断る理由にしない（"Domain.Ledger.PostingService"）。
decideReceived :: BookCommand -> BookState -> Either [BookError] [DomainEvent]
decideReceived = decideOn Journal.Receiving


decideOn :: Journal.Occasion -> BookCommand -> BookState -> Either [BookError] [DomainEvent]
decideOn occasion command state = case command of
    CreateBook i settings officeId office yearStart yearEnd ids org founder
        | isJust (bookIdentity state) -> Left [BookAlreadyCreated]
        | otherwise ->
            createInitialState state i settings (officeId, office) yearStart yearEnd ids org founder
    _ -> case bookIdentity state of
        Nothing -> Left [BookNotCreated]
        Just book -> do
            decided <- decideInBook occasion book command state
            validatePlannedResources state decided
            pure (decided <> withdrawnPlans decided)
    where
        -- 取消・訂正がどの経路で決まっても、取り消した仕訳の期首の取崩しの予定を同じ Tx で取りやめる（MG13）
        withdrawnPlans decided =
            map
                ManagementEvent
                ( Management.withdrawReversedPlans
                    (bookLedger state)
                    (bookManagement state)
                    [event | JournalEvent event <- decided]
                )


decideInBook
    :: Journal.Occasion -> Book -> BookCommand -> BookState -> Either [BookError] [DomainEvent]
decideInBook occasion book command state = case command of
    CreateBook {} -> Left [BookAlreadyCreated]
    WriteMembership membershipContext membership ->
        events BookMembershipError MembershipEvent $
            Membership.decide membershipContext membership (bookMembership state)
    WriteActor actorContext actorCommand -> case bookActors state of
        Nothing -> Left [ActorRegistryUnavailable]
        Just registry ->
            events BookActorError ActorEvent $
                Actor.decide actorContext actorCommand registry
    ChangeBookSetting setting reason ->
        single BookSettingError BookEvent $
            Settings.changeSetting (not (null (Journal.findPostedEntries ledger))) setting reason book
    WriteFact fact ->
        events BookFactError FactEvent $
            Fact.decide
                (Fact.FactContext (exists . RefObservation) (bookCounterparties state))
                fact
                (bookFacts state)
    WriteJournal journal -> do
        validateJournalReferences state journal
        events BookJournalError JournalEvent (Journal.decide posting journal ledger)
    WriteEvidence evidence ->
        events BookEvidenceError EvidenceEvent $
            Evidence.decide
                (Evidence.EvidenceContext exists adoptedRuleRef (bookCounterparties state))
                evidence
                (bookEvidence state)
    AdoptPolicy policy ->
        events BookPolicyError PolicyEvent $
            Policy.decide (Closing.closedThrough (bookClosings state)) policy (bookPolicies state)
    WriteAssessment assessment ->
        events
            BookAssessmentError
            AssessmentEvent
            (A.decide (assessmentContext state) assessment (bookAssessments state))
    WriteLegalRules adoption ->
        events BookLegalRuleError LegalRuleEvent (LegalRule.decide adoption (bookLegalRules state))
    WriteDecision decision ->
        events BookDecisionError decisionEvent $
            Decision.decide decisionContext decision (bookDecisions state)
    WriteIngestion ingestion ->
        events BookIngestionError ingestionEvent $
            Ingestion.decide ingestionContext ingestion (bookIngestion state)
    WriteReconciliation reconciliation ->
        events BookReconciliationError ReconciliationEvent $
            Reconciliation.decide (reconciliationContext state) reconciliation (bookReconciliation state)
    WriteAsset asset ->
        events BookAssetError assetEvent $
            Asset.decide (Asset.AssetContext decisionContext (bookDecisions state)) asset (bookAssets state)
    WriteAccount account ->
        single BookAccountError AccountEvent (Account.decide (accountUsage state) account chart)
    WriteOffice office ->
        events BookOfficeError OfficeEvent (Office.decide office (bookOffices state))
    WriteCounterparty counterparty ->
        events
            BookCounterpartyError
            CounterpartyEvent
            (Counterparty.decide counterparty (bookCounterparties state))
    WriteJournalTemplate template ->
        events
            BookJournalTemplateError
            JournalTemplateEvent
            (JournalTemplate.decide templateContext template (bookJournalTemplates state))
    ExpandJournalTemplate entry templateId date description amounts reason ->
        expandJournalTemplate entry templateId date description amounts reason
    WriteContract contract ->
        events BookContractError ContractEvent $
            Contract.decide
                (contractContext state)
                contract
                (bookContracts state)
    WriteDeadline deadline ->
        events BookDeadlineError DeadlineEvent $
            Deadline.decide (deadlineContext state) deadline (bookDeadlines state)
    WritePeriod period ->
        single BookPeriodError PeriodEvent (Period.decide period (bookYears state))
    WriteTaxpayer taxpayer ->
        events BookTaxpayerError TaxpayerEvent $
            Taxpayer.decide (taxpayerContext state) taxpayer (bookTaxpayer state)
    WritePreservation preservation ->
        events BookPreservationError PreservationEvent $
            Preservation.decide (preservationContext state) preservation (bookPreservation state)
    WriteStorage storage ->
        events BookStorageError StorageEvent $
            Storage.decide (storageContext state) storage (bookStorage state)
    WriteTax tax ->
        events BookTaxError TaxEvent $
            Tax.decide (taxContext state) tax (bookTax state)
    Redact redaction -> do
        (redacted, removed) <-
            first (map BookRedactionError) $
                Redaction.decideRedaction (redactionContext state) redaction (bookRedactions state)
        pure (map RedactionEvent redacted <> map StorageEvent removed)
    WriteClearing clearing ->
        events BookClearingError ClearingEvent $
            Clearing.decide (Correction.clearingContextFor context ledger) clearing (bookClearing state)
    CorrectJournal correction -> do
        result <-
            first
                (map BookCorrectionError)
                (Correction.decideCorrection context correction ledger (bookClearing state))
        pure
            ( map ClearingEvent (Correction.clearingEvents result)
                <> map JournalEvent (Correction.journalEvents result)
            )
    WriteManagement managementCommand ->
        events BookManagementError ManagementEvent $
            Management.decide (managementContext state) managementCommand (bookManagement state)
    WriteAgent agentCommand ->
        events BookAgentError AgentEvent $
            AgentActor.decide agentCommand (bookAgents state)
    WriteTaxReturn taxReturnCommand ->
        events BookTaxReturnError TaxReturnEvent $
            TaxReturn.decide taxReturnCommand (bookTaxReturns state)
    WriteProductionProject projectCommand ->
        events BookProductionProjectError ProductionProjectEvent $
            ProductionProject.decide projectCommand (bookProductionProjects state)
    WriteRoyalty royaltyCommand ->
        events BookRoyaltyError RoyaltyEvent $
            Royalty.decide royaltyCommand (bookRoyalties state)
    WriteLabel labelCommand ->
        events BookLabelError LabelEvent $
            Label.decide (`State.hasTransaction` state) labelCommand (bookLabels state)
    WriteLifecycle lifecycleCommand ->
        events BookLifecycleError LifecycleEvent $
            Lifecycle.decide
                (map Period.fiscalYearId (Period.fiscalYears (bookYears state)))
                lifecycleCommand
                (bookLifecycle state)
    DraftSchedulePayment entry candidate ->
        bimap
            (map candidateError)
            (\(drafted, assigned) -> JournalEvent drafted : map ContractEvent assigned)
            (SettlementService.draftPayment (contractContext state) ledger entry candidate (bookContracts state))
    DraftScheduleInterest entry candidate ->
        bimap
            (map candidateError)
            (pure . JournalEvent)
            (SettlementService.draftInterest (contractContext state) ledger entry candidate (bookContracts state))
    DraftRecurrence entry occurrence amounts ->
        bimap
            (map BookManagementError)
            (pure . JournalEvent)
            (Management.draftRecurrence (managementContext state) entry occurrence amounts (bookManagement state))
    DraftScheduledReversal entry original today ->
        bimap
            (map BookManagementError)
            (pure . JournalEvent)
            ( Management.draftScheduledReversal
                (managementContext state)
                entry
                original
                today
                (bookManagement state)
            )
    WriteClosing inputs closing -> do
        snapshot <- bookReportContext [] state
        let
            closingContext =
                Closing.ClosingContext
                    (bookYears state)
                    snapshot
                    (flip (readiness inputs) state)
                    (flip bookPoliciesDuring state)
        events BookClosingError closingEvent $
            Closing.decide closingContext closing (bookClosings state) (bookReports state)
    ApproveReport i date ->
        bimap
            (pure . BookReportError)
            (pure . ReportEvent)
            (Report.approveReport i date (bookReports state))
    IssueReport i delivery ->
        bimap
            (pure . BookReportError)
            (pure . ReportEvent)
            (Report.issueReport i delivery (bookReports state))
    FinalizeReport i specification edition ->
        (\case Report.NewReport event -> [ReportEvent event]; Report.ExistingReport _ -> [])
            <$> finalizeBookReport i specification edition state
    AmendReport i edition ->
        (\case Report.NewReport event -> [ReportEvent event]; Report.ExistingReport _ -> [])
            <$> amendBookReport i edition state
    where
        events wrapError wrapEvent = bimap (map wrapError) (map wrapEvent)
        single wrapError wrapEvent = bimap (map wrapError) (pure . wrapEvent)
        exists = flip entityExists state
        adoptedRuleRef i v = LegalRule.ruleRef <$> LegalRule.findAdoptedRule i v (bookLegalRules state)
        chart = bookChart state
        ledger = bookLedger state
        context =
            Correction.CorrectionContext
                chart
                (findBookPeriod state)
                ( case occasion of
                    Journal.Recording -> toList (Period.findFirstDay (bookYears state))
                    Journal.Receiving -> map Period.yearStart (Period.fiscalYears (bookYears state))
                )
                occasion
                (bookCounterparties state)
                (bookManagement state)
                (bookOffices state)
        posting = Correction.postingContextFor context ledger (bookClearing state)
        templateContext =
            JournalTemplate.JournalTemplateContext chart (bookCounterparties state)
        -- 展開は下書きの記録だけ（MS8）。辞書 ID は下書きに残さない
        expandJournalTemplate entry templateId date description amounts reason =
            case JournalTemplate.findJournalTemplate templateId (bookJournalTemplates state) of
                Nothing ->
                    Left [BookJournalTemplateError (JournalTemplate.JournalTemplateNotFound templateId)]
                Just template -> do
                    draft <-
                        first
                            (map BookJournalTemplateError)
                            ( JournalTemplate.expandTemplate
                                templateContext
                                date
                                description
                                amounts
                                reason
                                template
                            )
                    events
                        BookJournalError
                        JournalEvent
                        (Journal.decide posting (Journal.CreateDraft entry draft) ledger)
        decisionContext =
            Decision.DecisionContext
                (bookFacts state)
                (bookPolicies state)
                exists
                posting
                ledger
                (A.isConfirmedError (bookAssessments state))
                (bookYears state)
        ingestionContext = Ingestion.IngestionContext (bookEvidence state) (exists . RefAccount) availableFact
        availableFact i = (Fact.factStatus <$> Fact.findFact i (bookFacts state)) == Just Fact.Confirmed
