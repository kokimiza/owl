-- | 届いた明細の取込と照合の記録の、やり直し（eyrie の設計書 8.4「同じ明細や証憑の取込」「消込と照合」）。
module Domain.Book.Step.Statement
    ( redecideIngestion
    , redecideReconciliation
    , redecideSamePair
    )
where

import Data.Bifunctor (bimap)

import Data.Map.Strict qualified as Map

import Domain.Book (BookCommand (..), BookError (..), decideReceived)
import Domain.Book.Context (ingestionContext, reconciliationContextSeen)
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Event
import Domain.Shared.Occasion (Occasion (..))

import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Reconciliation qualified as Reconciliation


type Redecide = BookState -> Either [BookError] [DomainEvent]


-- | 取込と行の扱い。@knew@ は、その範囲を書いた人を知っていたか。
redecideIngestion :: (Cell -> Bool) -> Ingestion.IngestionEvent -> Redecide
redecideIngestion knew event = case event of
    Ingestion.StatementImported batch rows -> \state ->
        bimap (map BookIngestionError) (pure . IngestionEvent) $
            Ingestion.receiveImport
                (ingestionContext Receiving state)
                (knew . ImportCell)
                batch
                rows
                (bookIngestion state)
    _ -> maybe (const (Right [])) (decideReceived . WriteIngestion) (Ingestion.commandOf event)


{- | 照合の記録。結果と組の候補は、書いた人が知っていた記帳と取込だけから求め直す。

並行した記帳・取消は断らず、確定した照合には'CHK-REC-03'が示す。
-}
redecideReconciliation :: (Cell -> Bool) -> Reconciliation.ReconciliationEvent -> Redecide
redecideReconciliation knew event state = reconcileOn knew (bookReconciliation state) event state


-- | 知らずに付けた、同じ組の根拠の確かめ直し。先に付いた組は、なかったものとして見る。
redecideSamePair
    :: (Cell -> Bool) -> Reconciliation.ReconciliationId -> Reconciliation.Pair -> Redecide
redecideSamePair knew i pair state =
    reconcileOn
        knew
        (Reconciliation.withoutPair i pair (bookReconciliation state))
        (Reconciliation.ItemsPaired i pair)
        state


reconcileOn
    :: (Cell -> Bool)
    -> Reconciliation.ReconciliationState
    -> Reconciliation.ReconciliationEvent
    -> Redecide
reconcileOn knew reconciliations event state =
    bimap (map BookReconciliationError) (map ReconciliationEvent) $
        Reconciliation.decide context (Reconciliation.commandOf event) reconciliations
    where
        context = reconciliationContextSeen Receiving ledger rowsOf state
        ledger = Journal.withoutPostings (not . knew . PostingCell) (bookLedger state)
        rows =
            Map.fromListWith
                (flip (<>))
                [ (Ingestion.observationBatch row, [row])
                | row <- Map.elems (Ingestion.observationsKnowing (knew . ImportCell) (bookIngestion state))
                ]
        rowsOf i = Map.findWithDefault [] i rows
