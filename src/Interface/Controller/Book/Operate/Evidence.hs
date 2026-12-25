-- | 証憑の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Evidence (evidenceWrite) where

import Application.Command.Evidence.ChangeEvidenceCounterparty (changeEvidenceCounterparty)
import Application.Command.Evidence.ConfirmDocumentFields (confirmDocumentFields)
import Application.Command.Evidence.LinkEvidence (linkEvidence)
import Application.Command.Evidence.RevokeWaiver (revokeWaiver)
import Application.Command.Evidence.SupersedeEvidence (supersedeEvidence)
import Application.Command.Evidence.UnlinkEvidence (unlinkEvidence)
import Application.Command.Evidence.WaiveEvidence (waiveEvidence)
import Application.Command.Evidence.WithdrawEvidence (withdrawEvidence)
import Application.Port.Evidence.ChangeEvidenceCounterparty
    ( ChangeEvidenceCounterpartyResponse (..)
    )
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsResponse (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceResponse (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverResponse (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceResponse (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceResponse (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceResponse (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Evidence
import Interface.Controller.Book.Operate.Write


evidenceWrite :: EvidenceOperation -> Write
evidenceWrite = \case
    LinkEvidenceOp r -> Write (with linkEvidence r) EvidenceLinked (pure . responseLink) none
    UnlinkEvidenceOp r -> Write (with unlinkEvidence r) EvidenceUnlinked (pure . responseUnlinkedLink) none
    SupersedeEvidenceOp r ->
        Write (with supersedeEvidence r) EvidenceSuperseded (pure . responseSupersededEvidence) none
    WithdrawEvidenceOp r -> Write (with withdrawEvidence r) EvidenceWithdrawn (pure . responseWithdrawnEvidence) none
    WaiveEvidenceOp r -> Write (with waiveEvidence r) EvidenceWaived (pure . responseWaiver) none
    RevokeWaiverOp r -> Write (with revokeWaiver r) WaiverRevoked (pure . responseRevokedWaiver) none
    ChangeEvidenceCounterpartyOp r ->
        Write
            (with changeEvidenceCounterparty r)
            EvidenceCounterpartyChanged
            (pure . responseEvidenceCounterparty)
            none
    ConfirmDocumentFieldsOp r ->
        Write (with confirmDocumentFields r) FieldsConfirmed (pure . responseConfirmedEvidence) none
