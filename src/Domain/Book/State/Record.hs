-- | 帳簿の状態：各集約の状態の組と、その読み取り（設計書 4.3）。構成子は 'Domain.Book.State' だけが使う。
module Domain.Book.State.Record
    ( BookState (..)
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
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Settings hiding (applyEvent)
import Domain.Book.Transaction
import Domain.Shared.Id

import Domain.Actor.Registry qualified as ActorRegistry
import Domain.AgentActor qualified as AgentActor
import Domain.Assessment qualified as A
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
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
import Domain.OriginalErasure qualified as OriginalErasure
import Domain.Reporting qualified as Report
import Domain.Royalty qualified as Royalty
import Domain.Storage qualified as Storage
import Domain.Tax qualified as Tax
import Domain.TaxReturn qualified as TaxReturn
import Domain.Taxpayer qualified as Taxpayer


{- | 欄は正格にする。記録を反映するたびに各集約の状態を計算し終え、反映の連なりを先送りの計算として溜めない
（帳簿を開くたびに全件を再生する。設計書 9.13.1・12.4）。
-}
data BookState = BookState {
    identityState :: !(Maybe Book)
    , accountState :: !Account.ChartState
    , periodState :: !Period.FiscalYearState
    , policyState :: !Policy.PolicyState
    , factState :: !Fact.FactState
    , ledgerState :: !Journal.LedgerState
    , evidenceState :: !Evidence.EvidenceState
    , assessmentState :: !A.AssessmentState
    , legalRuleState :: !LegalRule.LegalRuleState
    , decisionState :: !Decision.DecisionState
    , ingestionState :: !Ingestion.IngestionState
    , clearingState :: !Clearing.ClearingState
    , reconciliationState :: !Reconciliation.ReconciliationState
    , assetState :: !Asset.AssetState
    , closingState :: !Closing.ClosingState
    , reportState :: !Report.ReportState
    , officeState :: !Office.OfficeState
    , counterpartyState :: !Counterparty.CounterpartyState
    , journalTemplateState :: !JournalTemplate.JournalTemplateState
    , contractState :: !Contract.ContractState
    , deadlineState :: !Deadline.DeadlineCompletionState
    , taxpayerState :: !Taxpayer.TaxpayerState
    , preservationState :: !Preservation.PreservationState
    , storageState :: !Storage.StorageState
    , taxState :: !Tax.TaxState
    , redactionState :: !Redaction.RedactionState
    , originalErasureState :: !OriginalErasure.OriginalErasureState
    , membershipState :: !Membership.MembershipState
    , actorState :: !(Maybe ActorRegistry.ActorRegistry)
    , managementState :: !Management.ManagementState
    , agentState :: !AgentActor.AgentState
    , taxReturnState :: !TaxReturn.TaxReturnState
    , productionProjectState :: !ProductionProject.ProductionProjectState
    , royaltyState :: !Royalty.RoyaltyState
    , labelState :: !Label.LabelState
    , lifecycleState :: !Lifecycle.LifecycleState
    , -- この Tx で Membership の変更により Epoch が進んだか（利用者の変更の適用 Epoch の判定）
      epochAdvancedInTx :: !Bool
    , -- この Tx に利用者の構成の変更があり、記録のときに Epoch を進めるか
      actorAdvancePending :: !Bool
    , headState :: !(Maybe (Id 'KTx))
    , transactions :: !(Map (Id 'KTx) TxHeader)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyBookState :: BookState
emptyBookState =
    BookState
        Nothing
        Account.emptyChart
        Period.emptyYears
        Policy.emptyPolicyState
        Fact.emptyFactState
        Journal.emptyLedger
        Evidence.emptyEvidenceState
        A.emptyAssessments
        LegalRule.emptyLegalRuleState
        Decision.emptyDecisionState
        Ingestion.emptyIngestion
        Clearing.emptyClearingState
        Reconciliation.emptyReconciliations
        Asset.emptyAssets
        Closing.emptyClosings
        Report.emptyReports
        Office.emptyOffices
        Counterparty.emptyCounterparties
        JournalTemplate.emptyJournalTemplates
        Contract.emptyContracts
        Deadline.emptyDeadlineCompletions
        Taxpayer.emptyTaxpayers
        Preservation.emptyPreservation
        Storage.emptyStorage
        Tax.emptyTaxState
        Redaction.emptyRedactions
        OriginalErasure.emptyOriginalErasure
        Membership.emptyMembership
        Nothing
        Management.emptyManagement
        AgentActor.emptyAgents
        TaxReturn.emptyTaxReturns
        ProductionProject.emptyProductionProjects
        Royalty.emptyRoyalties
        Label.emptyLabels
        Lifecycle.emptyLifecycle
        False
        False
        Nothing
        Map.empty


bookIdentity :: BookState -> Maybe Book
bookIdentity = identityState


bookChart :: BookState -> Account.ChartState
bookChart = accountState


bookYears :: BookState -> Period.FiscalYearState
bookYears = periodState


bookPolicies :: BookState -> Policy.PolicyState
bookPolicies = policyState


bookFacts :: BookState -> Fact.FactState
bookFacts = factState


bookHead :: BookState -> Maybe (Id 'KTx)
bookHead = headState


bookLedger :: BookState -> Journal.LedgerState
bookLedger = ledgerState


bookEvidence :: BookState -> Evidence.EvidenceState
bookEvidence = evidenceState


bookAssessments :: BookState -> A.AssessmentState
bookAssessments = assessmentState


-- | 帳簿が採用した法令の規則の組（写し）。
bookLegalRules :: BookState -> LegalRule.LegalRuleState
bookLegalRules = legalRuleState


bookDecisions :: BookState -> Decision.DecisionState
bookDecisions = decisionState


bookIngestion :: BookState -> Ingestion.IngestionState
bookIngestion = ingestionState


bookClearing :: BookState -> Clearing.ClearingState
bookClearing = clearingState


bookReconciliation :: BookState -> Reconciliation.ReconciliationState
bookReconciliation = reconciliationState


bookAssets :: BookState -> Asset.AssetState
bookAssets = assetState


bookClosings :: BookState -> Closing.ClosingState
bookClosings = closingState


bookReports :: BookState -> Report.ReportState
bookReports = reportState


bookOffices :: BookState -> Office.OfficeState
bookOffices = officeState


bookCounterparties :: BookState -> Counterparty.CounterpartyState
bookCounterparties = counterpartyState


bookJournalTemplates :: BookState -> JournalTemplate.JournalTemplateState
bookJournalTemplates = journalTemplateState


bookContracts :: BookState -> Contract.ContractState
bookContracts = contractState


bookDeadlines :: BookState -> Deadline.DeadlineCompletionState
bookDeadlines = deadlineState


bookTaxpayer :: BookState -> Taxpayer.TaxpayerState
bookTaxpayer = taxpayerState


bookPreservation :: BookState -> Preservation.PreservationState
bookPreservation = preservationState


bookStorage :: BookState -> Storage.StorageState
bookStorage = storageState


bookTax :: BookState -> Tax.TaxState
bookTax = taxState


bookRedactions :: BookState -> Redaction.RedactionState
bookRedactions = redactionState


bookOriginalErasure :: BookState -> OriginalErasure.OriginalErasureState
bookOriginalErasure = originalErasureState


withOriginalErasure :: OriginalErasure.OriginalErasureState -> BookState -> BookState
withOriginalErasure original state = state {originalErasureState = original}


bookMembership :: BookState -> Membership.MembershipState
bookMembership = membershipState


-- | 利用者の登録簿（6.25）。組織を作る前はない。
bookActors :: BookState -> Maybe ActorRegistry.ActorRegistry
bookActors = actorState


bookManagement :: BookState -> Management.ManagementState
bookManagement = managementState


bookAgents :: BookState -> AgentActor.AgentState
bookAgents = agentState


bookTaxReturns :: BookState -> TaxReturn.TaxReturnState
bookTaxReturns = taxReturnState


bookProductionProjects :: BookState -> ProductionProject.ProductionProjectState
bookProductionProjects = productionProjectState


bookRoyalties :: BookState -> Royalty.RoyaltyState
bookRoyalties = royaltyState


bookLabels :: BookState -> Label.LabelState
bookLabels = labelState


bookLifecycle :: BookState -> Lifecycle.LifecycleState
bookLifecycle = lifecycleState
