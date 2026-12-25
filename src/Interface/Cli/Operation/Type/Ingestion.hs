-- | 取り込んだ明細の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Ingestion (IngestionOperation (..)) where

import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileRequest (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationRequest (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationRequest (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateRequest (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateRequest (..))
import Application.Port.Ingestion.RelinkObservation (RelinkObservationRequest (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationRequest (..))


data IngestionOperation
    = DefineImportProfileOp DefineImportProfileRequest
    | IdentifyObservationOp IdentifyObservationRequest
    | RejectCandidateOp RejectCandidateRequest
    | MarkDuplicateOp MarkDuplicateRequest
    | IgnoreObservationOp IgnoreObservationRequest
    | UnresolveObservationOp UnresolveObservationRequest
    | RelinkObservationOp RelinkObservationRequest
    deriving stock (Eq, Show)
