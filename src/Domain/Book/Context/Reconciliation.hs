-- | 残高照合に渡す、明細の取込と観測の対応（設計書 6.10）。
module Domain.Book.Context.Reconciliation
    ( reconciliationContext
    , reconciliationContextSeen
    )
where

import Domain.Book.State
import Domain.Ledger.Journal (LedgerState)
import Domain.Shared.Occasion (Occasion (..))

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Reconciliation qualified as Reconciliation


reconciliationContext :: Occasion -> BookState -> Reconciliation.ReconciliationContext
reconciliationContext occasion state =
    reconciliationContextSeen
        occasion
        (bookLedger state)
        (`Ingestion.findBatchObservations` bookIngestion state)
        state


{- | 仕訳帳と取り込んだ行だけを、書いた人が見たものに替えた文脈。

照合の結果は、対象の期間の記帳と行から決まる。並行した記帳を断らないよう、書いた人が見たものから計算し直す。
証憑は、並行して取り下げられていても、受け取るときは断らない。
-}
reconciliationContextSeen
    :: Occasion
    -> LedgerState
    -> (Ingestion.ImportId -> [Ingestion.Observation])
    -> BookState
    -> Reconciliation.ReconciliationContext
reconciliationContextSeen occasion ledger rowsOf state =
    Reconciliation.ReconciliationContext side source ledger trace evidence
    where
        side i = do
            account <- Account.findAccount i (bookChart state)
            if Account.reconcilable account && Account.postable account
                then Just (Account.deriveNormalSide account)
                else Nothing
        source i = do
            batch <- Ingestion.findImport i (bookIngestion state)
            let
                coverage = case Ingestion.batchCoverage batch of
                    Just (Ingestion.DeclaredCoverage range) -> Just range
                    Just (Ingestion.InferredCoverage range) -> Just range
                    Nothing -> Nothing
            pure
                ( Reconciliation.StatementSource
                    (Ingestion.batchAccount batch)
                    coverage
                    [ Reconciliation.StatementObservation
                        (Ingestion.observationId observation)
                        (Ingestion.rowDate row)
                        (Ingestion.rowAmount row)
                        (Ingestion.rowBalance row)
                        matched
                    | observation <- rowsOf i
                    , Just matched <- [traceable (Ingestion.observationResolution observation)]
                    , let
                        row = Ingestion.observationNormalized observation
                    ]
                )
        traceable (Ingestion.Duplicate _ _) = Nothing
        traceable (Ingestion.Ignored _) = Nothing
        traceable (Ingestion.Identified i _ _) = Just (Just i)
        traceable Ingestion.Unresolved = Just Nothing
        trace i = Decision.confirmedDecisionsForFact i (bookDecisions state)
        evidence i = case Evidence.evidenceStatus <$> Evidence.findEvidence i (bookEvidence state) of
            Just status -> status == Evidence.Current || occasion == Receiving
            Nothing -> False
