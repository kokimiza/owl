-- | 法定保存の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Compliance (ComplianceOperation (..)) where

import Application.Port.Compliance.ClassifyEvidence (ClassifyEvidenceRequest (..))
import Application.Port.Compliance.DeclarePractice (DeclarePracticeRequest (..))
import Application.Port.Compliance.EstablishObligation (EstablishObligationRequest (..))
import Application.Port.Compliance.ReassessCompliance (ReassessComplianceRequest (..))
import Application.Port.Compliance.RecalculateRetention (RecalculateRetentionRequest (..))
import Application.Port.Compliance.RecordPreservation (RecordPreservationRequest (..))
import Application.Port.Compliance.ReleaseObligation (ReleaseObligationRequest (..))


data ComplianceOperation
    = ReassessComplianceOp ReassessComplianceRequest
    | ClassifyEvidenceOp ClassifyEvidenceRequest
    | EstablishObligationOp EstablishObligationRequest
    | RecalculateRetentionOp RecalculateRetentionRequest
    | ReleaseObligationOp ReleaseObligationRequest
    | RecordPreservationOp RecordPreservationRequest
    | DeclarePracticeOp DeclarePracticeRequest
    deriving stock (Eq, Show)
