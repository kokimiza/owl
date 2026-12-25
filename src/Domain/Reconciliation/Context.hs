-- | 照合の文脈と失敗。対象の期間の観測と仕訳明細を取り出す。
module Domain.Reconciliation.Context
    ( StatementObservation (..)
    , StatementSource (..)
    , ReconciliationContext (..)
    , ReconciliationError (..)
    , observationsFor
    , linesFor
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId, Side)
import Domain.Decision (DecisionId)
import Domain.Evidence (EvidenceId)
import Domain.Fact (FactId)
import Domain.Ingestion (ImportId, ObservationId)
import Domain.Ledger.Journal (LedgerState)
import Domain.Reconciliation.Record
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))

import Domain.Ledger.Journal qualified as Journal


data StatementObservation = StatementObservation ObservationId Day Money (Maybe Money) (Maybe FactId)
    deriving stock (Data, Eq, Generic, Show)


data StatementSource = StatementSource AccountId (Maybe DateRange) [StatementObservation]
    deriving stock (Data, Eq, Generic, Show)


data ReconciliationContext = ReconciliationContext {
    reconciliationAccountSide :: AccountId -> Maybe Side
    , findStatementSource :: ImportId -> Maybe StatementSource
    , reconciliationLedger :: LedgerState
    , traceDecisions :: FactId -> Set DecisionId
    , statementEvidenceExists :: EvidenceId -> Bool
    }


data ReconciliationError
    = DuplicateReconciliationId ReconciliationId
    | ReconciliationNotFound ReconciliationId
    | ReconciliationNotDraft ReconciliationId
    | InvalidReconciliationReplacement ReconciliationId
    | AccountNotReconcilable AccountId
    | SourceAccountMismatch ImportId
    | SourceNotFound ImportId
    | StatementBalanceOutsideCoverage Day
    | StatementEvidenceUnavailable EvidenceId
    | ObservationAlreadyPaired ObservationId
    | LineAlreadyPaired LineId
    | ObservationOutsideReconciliation ObservationId
    | LineOutsideReconciliation LineId
    | ObservationNotPaired ObservationId
    | TraceNotUnique ObservationId
    | DifferenceAlreadyJustified (Either ObservationId LineId)
    | DifferenceAlreadyPaired (Either ObservationId LineId)
    deriving stock (Data, Eq, Generic, Show)


observationsFor :: ReconciliationContext -> Reconciliation -> Map ObservationId StatementObservation
observationsFor context rec =
    Map.fromList
        [ (i, row)
        | source <- recSources rec
        , Just (StatementSource _ _ observations) <- [findStatementSource context source]
        , row@(StatementObservation i date _ _ _) <- observations
        , containsDay (recCoverage rec) date
        ]


linesFor :: LedgerState -> Reconciliation -> Map LineId (Journal.JournalEntry, Journal.JournalLine)
linesFor ledger rec =
    Map.fromList
        [ (LineId (Journal.entryId entry) (Journal.lineNo line), (entry, line))
        | entry <- Journal.findActiveEntries ledger
        , containsDay (recCoverage rec) (Journal.accountingDate entry)
        , line <- Journal.journalLines entry
        , Journal.lineAccount line == recAccount rec
        ]
