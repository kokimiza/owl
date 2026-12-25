-- | 取り込んだ明細の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Ingestion (ingestionWrite) where

import Application.Command.Ingestion.DefineImportProfile (defineImportProfile)
import Application.Command.Ingestion.IdentifyObservation (identifyObservation)
import Application.Command.Ingestion.IgnoreObservation (ignoreObservation)
import Application.Command.Ingestion.MarkDuplicate (markDuplicate)
import Application.Command.Ingestion.RejectCandidate (rejectCandidate)
import Application.Command.Ingestion.RelinkObservation (relinkObservation)
import Application.Command.Ingestion.UnresolveObservation (unresolveObservation)
import Application.Port.Ingestion.DefineImportProfile (DefineImportProfileResponse (..))
import Application.Port.Ingestion.IdentifyObservation (IdentifyObservationResponse (..))
import Application.Port.Ingestion.IgnoreObservation (IgnoreObservationResponse (..))
import Application.Port.Ingestion.MarkDuplicate (MarkDuplicateResponse (..))
import Application.Port.Ingestion.RejectCandidate (RejectCandidateResponse (..))
import Application.Port.Ingestion.RelinkObservation (RelinkObservationResponse (..))
import Application.Port.Ingestion.UnresolveObservation (UnresolveObservationResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Ingestion
import Interface.Controller.Book.Operate.Write


ingestionWrite :: IngestionOperation -> Write
ingestionWrite = \case
    DefineImportProfileOp r -> Write (with defineImportProfile r) ProfileDefined (pure . responseProfile) none
    IdentifyObservationOp r ->
        Write (with identifyObservation r) ObservationIdentified (pure . responseIdentifiedObservation) none
    RejectCandidateOp r ->
        Write (with rejectCandidate r) CandidateRejected (pure . responseRejectingObservation) none
    MarkDuplicateOp r -> Write (with markDuplicate r) DuplicateMarked (pure . responseDuplicateObservation) none
    IgnoreObservationOp r ->
        Write (with ignoreObservation r) ObservationIgnored (pure . responseIgnoredObservation) none
    UnresolveObservationOp r ->
        Write
            (with unresolveObservation r)
            ObservationUnresolved
            (pure . responseUnresolvedObservation)
            none
    RelinkObservationOp r ->
        Write (with relinkObservation r) ObservationRelinked (pure . responseRelinkedObservation) none
