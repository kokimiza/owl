-- | 帳簿の状態：各集約の状態の組と、イベントの反映（設計書 4.3）。構成子は公開しない。
module Domain.Book.State
    ( BookState
    , emptyBookState
    , bookIdentity
    , bookChart
    , bookYears
    , bookPolicies
    , bookFacts
    , bookHead
    , bookLedger
    , bookEvidence
    , bookAssessments
    , bookLegalRules
    , bookDecisions
    , bookIngestion
    , bookClearing
    , bookReconciliation
    , bookAssets
    , bookClosings
    , bookReports
    , bookOffices
    , bookCounterparties
    , bookJournalTemplates
    , bookContracts
    , bookDeadlines
    , bookTaxpayer
    , bookPreservation
    , bookStorage
    , bookTax
    , bookRedactions
    , bookOriginalErasure
    , withOriginalErasure
    , bookMembership
    , bookActors
    , bookManagement
    , bookAgents
    , bookTaxReturns
    , bookProductionProjects
    , bookRoyalties
    , bookLabels
    , bookLifecycle
    , recordTransaction
    , hasTransaction
    , bookTransactionIds
    , hasAnyTransaction
    , entityExists
    , applyEvent
    , uniteClearings
    , adoptWording
    )
where

import Data.Maybe (isJust)

import Data.Map.Strict qualified as Map

import Domain.Book.State.Record
import Domain.Book.State.Wording
import Domain.Book.Transaction
import Domain.Event
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id
import Domain.Shared.Ref (EntityRef (..))

import Domain.Actor.Registry qualified as ActorRegistry
import Domain.AgentActor qualified as AgentActor
import Domain.Assessment qualified as A
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Book.Settings qualified as Settings
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Contract qualified as Contract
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


{- | Tx を記録し、末端にする。

利用者の構成の変更を含む Tx は、Membership の変更で既に進んでいなければ、
ここで Epoch を一度だけ進める（変更は次の Epoch から効く。6.25.1）。
-}
recordTransaction :: TxHeader -> BookState -> BookState
recordTransaction header state =
    state {
        headState = Just (txId header)
        , transactions = Map.insert (txId header) header (transactions state)
        , membershipState =
            if actorAdvancePending state && not (epochAdvancedInTx state)
                then Membership.advanceEpoch (bookMembership state)
                else bookMembership state
        , epochAdvancedInTx = False
        , actorAdvancePending = False
        }


-- | 帳簿にある Tx の識別子。
bookTransactionIds :: BookState -> [Id 'KTx]
bookTransactionIds = Map.keys . transactions


hasTransaction :: Id 'KTx -> BookState -> Bool
hasTransaction i = Map.member i . transactions


hasAnyTransaction :: BookState -> Bool
hasAnyTransaction = not . Map.null . transactions


entityExists :: EntityRef -> BookState -> Bool
entityExists ref state = case ref of
    RefEvidence i -> isJust (Evidence.findEvidence i (bookEvidence state))
    RefObservation i -> isJust (Ingestion.findObservation i (bookIngestion state))
    RefFact i -> isJust (Fact.findFact i (bookFacts state))
    RefPolicy i -> isJust (Policy.findPolicyVersion i (bookPolicies state))
    RefAssessment i -> isJust (A.findAssessment i (bookAssessments state))
    RefDecision i -> isJust (Decision.findDecision i (bookDecisions state))
    RefJournal i -> isJust (Journal.findEntry i (bookLedger state))
    RefLine i -> isJust (Journal.findLineById i (bookLedger state))
    RefClearing i -> isJust (Clearing.findClearing i (bookClearing state))
    RefReconciliation i -> isJust (Reconciliation.findReconciliation i (bookReconciliation state))
    RefResource i -> isJust (Asset.findResource i (bookAssets state))
    RefOffice i -> isJust (Office.findOffice i (bookOffices state))
    RefSubaccount i -> any (Map.member i . Account.subaccountsOf) (Account.findAllAccounts (bookChart state))
    RefCounterparty i -> isJust (Counterparty.findCounterparty i (bookCounterparties state))
    RefImport i -> isJust (Ingestion.findImport i (bookIngestion state))
    RefAccount i -> isJust (Account.findAccount i (bookChart state))
    RefClose i -> isJust (Closing.findClose i (bookClosings state))
    RefReport i -> isJust (Report.findReport i (bookReports state))
    RefContract i -> isJust (Contract.findContract i (bookContracts state))


-- | 並行して記録された、まったく同じ消込を一つにまとめる。
uniteClearings :: Clearing.ClearingId -> Clearing.Clearing -> BookState -> BookState
uniteClearings i c state = state {clearingState = Clearing.uniteClearing i c (bookClearing state)}


applyEvent :: BookState -> DomainEvent -> BookState
applyEvent state = \case
    BookEvent event -> state {identityState = Settings.applyEvent (bookIdentity state) event}
    AccountEvent event -> state {accountState = Account.applyEvent (bookChart state) event}
    PeriodEvent event -> state {periodState = Period.applyEvent (bookYears state) event}
    PolicyEvent event -> state {policyState = Policy.applyEvent (bookPolicies state) event}
    FactEvent event -> state {factState = Fact.applyEvent (bookFacts state) event}
    JournalEvent event -> state {ledgerState = Journal.applyEvent (bookLedger state) event}
    EvidenceEvent event -> state {evidenceState = Evidence.applyEvent (bookEvidence state) event}
    AssessmentEvent event -> state {assessmentState = A.applyEvent (bookAssessments state) event}
    LegalRuleEvent event -> state {legalRuleState = LegalRule.applyEvent (bookLegalRules state) event}
    DecisionEvent event -> state {decisionState = Decision.applyEvent (bookDecisions state) event}
    IngestionEvent event -> state {ingestionState = Ingestion.applyEvent (bookIngestion state) event}
    ClearingEvent event -> state {clearingState = Clearing.applyEvent (bookClearing state) event}
    ReconciliationEvent event -> state {reconciliationState = Reconciliation.applyEvent (bookReconciliation state) event}
    AssetEvent event -> state {assetState = Asset.applyEvent (bookAssets state) event}
    ClosingEvent event -> state {closingState = Closing.applyEvent (bookClosings state) event}
    ReportEvent event -> state {reportState = Report.applyEvent (bookReports state) event}
    OfficeEvent event -> state {officeState = Office.applyEvent (bookOffices state) event}
    CounterpartyEvent event ->
        state {counterpartyState = Counterparty.applyEvent (bookCounterparties state) event}
    JournalTemplateEvent event ->
        state {journalTemplateState = JournalTemplate.applyEvent (bookJournalTemplates state) event}
    ContractEvent event -> state {contractState = Contract.applyEvent (bookContracts state) event}
    DeadlineEvent event -> state {deadlineState = Deadline.applyEvent (bookDeadlines state) event}
    TaxpayerEvent event -> state {taxpayerState = Taxpayer.applyEvent (bookTaxpayer state) event}
    PreservationEvent event ->
        state {preservationState = Preservation.applyEvent (bookPreservation state) event}
    StorageEvent event -> state {storageState = Storage.applyEvent (bookStorage state) event}
    TaxEvent event -> state {taxState = Tax.applyEvent (bookTax state) event}
    RedactionEvent event -> state {redactionState = Redaction.applyEvent (bookRedactions state) event}
    MembershipEvent event ->
        let
            before = Membership.membershipEpoch (bookMembership state)
            after = Membership.applyEvent (bookMembership state) event
            created = case event of
                Membership.OrganizationCreated org _ _ _ _ ->
                    Just (ActorRegistry.emptyRegistry org)
                _ -> actorState state
        in
            state {
                membershipState = after
                , actorState = created
                , epochAdvancedInTx =
                    epochAdvancedInTx state
                        || Membership.membershipEpoch after > before
                }
    ManagementEvent event ->
        state {managementState = Management.applyEvent (bookManagement state) event}
    AgentEvent event -> state {agentState = AgentActor.applyEvent (bookAgents state) event}
    TaxReturnEvent event ->
        state {taxReturnState = TaxReturn.applyEvent (bookTaxReturns state) event}
    ProductionProjectEvent event ->
        state {
            productionProjectState =
                ProductionProject.applyEvent (bookProductionProjects state) event
            }
    RoyaltyEvent event -> state {royaltyState = Royalty.applyEvent (bookRoyalties state) event}
    LabelEvent event -> state {labelState = Label.applyEvent (bookLabels state) event}
    LifecycleEvent event ->
        state {lifecycleState = Lifecycle.applyEvent (bookLifecycle state) event}
    ActorEvent event ->
        state {
            actorState =
                ActorRegistry.applyEvent txEpoch event <$> actorState state
            , actorAdvancePending =
                actorAdvancePending state || ActorRegistry.changesConfiguration event
            }
        where
            -- 適用の基準は Tx の Epoch。同じ Tx で Membership の変更が Epoch を
            -- 進めていたら、その一つ前が Tx の Epoch である。
            txEpoch
                | epochAdvancedInTx state =
                    case Membership.membershipEpoch (bookMembership state) of
                        Epoch n | n > 0 -> Epoch (n - 1)
                        epoch -> epoch
                | otherwise = Membership.membershipEpoch (bookMembership state)
