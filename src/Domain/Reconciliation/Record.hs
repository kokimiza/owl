-- | 照合（集約の子）。明細・組・差の理由・結果を持つ（設計書 6.12）。
module Domain.Reconciliation.Record
    ( ReconciliationId
    , ManualBalance (..)
    , RecResult (..)
    , ReconciliationStatus (..)
    , Reconciliation (..)
    , reconciliationId
    , reconciliationAccount
    , reconciliationCoverage
    , reconciliationStatus
    , reconciliationPairs
    , reconciliationSources
    , reconciliationJustifications
    , signedLine
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId, Side)
import Domain.Evidence (EvidenceId)
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Reconciliation.Pair
import Domain.Shared.Actor (Actor)
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..), functionalMoney)

import Domain.Ledger.Journal qualified as Journal


type ReconciliationId = Id 'KReconciliation


data ManualBalance = ManualBalance Day Money EvidenceId
    deriving stock (Data, Eq, Generic, Show)


data RecResult = RecResult {
    ledgerBalance :: Money
    , statementBalance :: Maybe Money
    , difference :: Maybe Money
    , unmatchedObservations :: [ObservationId]
    , unmatchedLines :: [LineId]
    , unexplained :: Maybe Money
    , coverageGaps :: [DateRange]
    }
    deriving stock (Data, Eq, Generic, Show)


data ReconciliationStatus
    = ReconciliationDraft
    | ReconciliationConfirmedStatus Actor RecResult
    | ReconciliationSupersededStatus ReconciliationId Actor RecResult
    deriving stock (Data, Eq, Generic, Show)


data Reconciliation = Reconciliation {
    recId :: !ReconciliationId
    , recAccount :: !AccountId
    , recSide :: !Side
    , recSources :: ![ImportId]
    , recCoverage :: !DateRange
    , recManualBalance :: !(Maybe ManualBalance)
    , recReplaces :: !(Maybe ReconciliationId)
    , recPairs :: !(Map ObservationId Pair)
    , recJustifications :: !(Map (Either ObservationId LineId) Justification)
    , recStatus :: !ReconciliationStatus
    }
    deriving stock (Data, Eq, Generic, Show)


reconciliationId :: Reconciliation -> ReconciliationId
reconciliationId = recId


reconciliationAccount :: Reconciliation -> AccountId
reconciliationAccount = recAccount


reconciliationCoverage :: Reconciliation -> DateRange
reconciliationCoverage = recCoverage


reconciliationStatus :: Reconciliation -> ReconciliationStatus
reconciliationStatus = recStatus


reconciliationPairs :: Reconciliation -> [Pair]
reconciliationPairs = Map.elems . recPairs


-- | 照合の対象にした取込（説明系の読み取りモデルが由来として使う）。
reconciliationSources :: Reconciliation -> [ImportId]
reconciliationSources = recSources


reconciliationJustifications :: Reconciliation -> [Justification]
reconciliationJustifications = Map.elems . recJustifications


signedLine :: Reconciliation -> Journal.JournalLine -> Money
signedLine rec = functionalMoney . Journal.amountOn (recSide rec)
