-- | 証憑の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Evidence (EvidenceOperation (..)) where

import Application.Port.Evidence.ChangeEvidenceCounterparty (ChangeEvidenceCounterpartyRequest (..))
import Application.Port.Evidence.ConfirmDocumentFields (ConfirmDocumentFieldsRequest (..))
import Application.Port.Evidence.LinkEvidence (LinkEvidenceRequest (..))
import Application.Port.Evidence.RevokeWaiver (RevokeWaiverRequest (..))
import Application.Port.Evidence.SupersedeEvidence (SupersedeEvidenceRequest (..))
import Application.Port.Evidence.UnlinkEvidence (UnlinkEvidenceRequest (..))
import Application.Port.Evidence.WaiveEvidence (WaiveEvidenceRequest (..))
import Application.Port.Evidence.WithdrawEvidence (WithdrawEvidenceRequest (..))


data EvidenceOperation
    = LinkEvidenceOp LinkEvidenceRequest
    | UnlinkEvidenceOp UnlinkEvidenceRequest
    | SupersedeEvidenceOp SupersedeEvidenceRequest
    | WithdrawEvidenceOp WithdrawEvidenceRequest
    | WaiveEvidenceOp WaiveEvidenceRequest
    | RevokeWaiverOp RevokeWaiverRequest
    | ChangeEvidenceCounterpartyOp ChangeEvidenceCounterpartyRequest
    | ConfirmDocumentFieldsOp ConfirmDocumentFieldsRequest
    deriving stock (Eq, Show)
