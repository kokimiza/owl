-- | 締めの前の点検の入力と、点検に共通の部品。
module Domain.Book.Readiness.Input
    ( CheckInputs (..)
    , emptyCheckInputs
    , ReadinessState (..)
    , checkRefs
    , inScopeEntries
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Period.FiscalYear (PeriodLookupResult)
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Ref

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Contract qualified as Contract
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Management qualified as Management
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.Office qualified as Office
import Domain.Period.FiscalYear qualified as FiscalYear
import Domain.Policy qualified as Policy
import Domain.Preservation qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report
import Domain.Tax qualified as Tax
import Domain.Taxpayer qualified as Taxpayer


data CheckInputs = CheckInputs {
    evidenceFiles :: Map Evidence.EvidenceId Evidence.FileStatus
    , externalChecks :: [CheckResult]
    , checkedAt :: Maybe UTCTime
    -- ^ 検証する時刻。日がたつと成り立たなくなる評価に使う。なければ、その検証は未実施になる
    }
    deriving stock (Data, Eq, Generic, Show)


emptyCheckInputs :: CheckInputs
emptyCheckInputs = CheckInputs Map.empty [] Nothing


data ReadinessState = ReadinessState {
    readinessChart :: Account.ChartState
    , readinessLedger :: Journal.LedgerState
    , readinessFacts :: Fact.FactState
    , readinessDecisions :: Decision.DecisionState
    , readinessAssessments :: Assessment.AssessmentState
    , readinessPolicies :: Policy.PolicyState
    , readinessIngestion :: Ingestion.IngestionState
    , readinessEvidence :: Evidence.EvidenceState
    , readinessReconciliation :: Reconciliation.ReconciliationState
    , readinessClearing :: Clearing.ClearingState
    , readinessAssets :: Asset.AssetState
    , readinessPeriodOf :: Day -> PeriodLookupResult
    , readinessReferenceExists :: EntityRef -> Bool
    , readinessRestatedErrors :: [Assessment.AssessmentId]
    -- ^ 修正再表示の版がある過年度誤謬の評価。
    , readinessOffices :: Office.OfficeState
    , readinessCounterparties :: Counterparty.CounterpartyState
    , readinessReports :: Report.ReportState
    , readinessPreservation :: Preservation.PreservationState
    , readinessPreservationContext :: Preservation.PreservationContext
    , readinessYears :: FiscalYear.FiscalYearState
    , readinessTaxpayer :: Taxpayer.TaxpayerState
    , readinessTax :: Tax.TaxState
    , readinessTaxContext :: Tax.TaxContext
    , readinessManagement :: Management.ManagementState
    , readinessContracts :: Contract.ContractState
    , readinessContractContext :: Contract.ContractContext
    }


checkRefs :: CheckId -> CheckStatus -> Bool -> [EntityRef] -> CheckResult
checkRefs key severity applicable refs
    | applicable = mkCheckResult key severity (map (Finding . pure) refs)
    | otherwise = notApplicable key


inScopeEntries
    :: DateRange
    -> (Journal.LedgerState -> [Journal.JournalEntry])
    -> ReadinessState
    -> [Journal.JournalEntry]
inScopeEntries range select = filter (containsDay range . Journal.accountingDate) . select . readinessLedger
