-- | 並行して記録された同じ内容をまとめた後に、示す文を選ぶ（eyrie の設計書 8.4「抹消できる値と`step`」）。
module Domain.Book.State.Wording (adoptWording) where

import Data.Data (Data)
import Data.Maybe (mapMaybe)

import Domain.Book.State.Record
import Domain.Event
import Domain.Redaction.Concealment (wordingOf)

import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal


{- | まとめた記録の、二つの文のうち示す方を選ぶ。

届いた順によらないよう、文を並べて小さい方にする。両方の記録は履歴に残る。
-}
adoptWording :: DomainEvent -> BookState -> BookState
adoptWording event book = case event of
    JournalEvent (Journal.JournalDrafted e)
        | any (e `precedes`) (Journal.findEntry (Journal.entryId e) ledger) ->
            book {ledgerState = Journal.adoptWording e ledger}
    EvidenceEvent acquired@(Evidence.DocumentFieldsExtracted i fields)
        | any (fields `precedes`) (Evidence.extractedFields =<< Evidence.findEvidence i evidence) ->
            book {evidenceState = Evidence.applyEvent evidence acquired}
    EvidenceEvent (Evidence.EvidenceAcquired e)
        | any (nameOf e <) (nameOf <$> Evidence.findEvidence (Evidence.evidenceId e) evidence) ->
            book {evidenceState = Evidence.adoptOriginalName e evidence}
    IngestionEvent (Ingestion.StatementImported batch rows)
        | any
            ((batch, rows) `precedes`)
            ((,present rows) <$> Ingestion.findImport (Ingestion.importId batch) ingestion) ->
            book {ingestionState = Ingestion.adoptWording batch rows ingestion}
    _ -> book
    where
        ledger = bookLedger book
        evidence = bookEvidence book
        ingestion = bookIngestion book
        nameOf = Evidence.artifactOriginalName . Evidence.originalArtifact
        present = mapMaybe ((`Ingestion.findObservation` ingestion) . Ingestion.observationId)
        precedes :: Data a => a -> a -> Bool
        precedes a b = wordingOf a < wordingOf b
