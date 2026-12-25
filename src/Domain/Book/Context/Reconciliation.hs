-- | 残高照合に渡す、明細の取込と観測の対応（設計書 6.10）。
module Domain.Book.Context.Reconciliation
    ( reconciliationContext
    )
where

import Domain.Book.State

import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Reconciliation qualified as Reconciliation


reconciliationContext :: BookState -> Reconciliation.ReconciliationContext
reconciliationContext state = Reconciliation.ReconciliationContext side source (bookLedger state) trace evidence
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
                    | observation <- Ingestion.findBatchObservations i (bookIngestion state)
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
        evidence i =
            (Evidence.evidenceStatus <$> Evidence.findEvidence i (bookEvidence state)) == Just Evidence.Current
