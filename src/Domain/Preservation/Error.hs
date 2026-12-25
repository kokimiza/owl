-- | 法定保存の判断の失敗（設計書 6.20）。
module Domain.Preservation.Error
    ( PreservationError (..)
    )
where

import Data.Data (Data)
import GHC.Generics (Generic)

import Domain.LegalRule (Condition, RuleSetVersion)
import Domain.Preservation.Compliance
import Domain.Preservation.Measure
import Domain.Preservation.Obligation
import Domain.Preservation.Retention
import Domain.Shared.Id
import Domain.Storage (LocationId)
import Domain.Taxpayer (TaxPeriodId)


data PreservationError
    = EvidenceNotFound (Id 'KEvidence)
    | ClassificationUnchanged (Id 'KEvidence)
    | UserClassificationPending
    | DuplicateObligationId ObligationId
    | ObligationNotFound ObligationId
    | TaxPeriodNotFound TaxPeriodId
    | RuleSetNotAdopted RuleSetVersion
    | BusinessYearNotFound TaxPeriodId
    | NotStatutory (Id 'KEvidence)
    | ObligationAlreadyReleased ObligationId
    | RetentionUnchanged ObligationId
    | -- | 保存義務が続く（E-PRS-002）
      ObligationActive ObligationId RetentionStatus
    | DuplicateRecordId RecordId
    | ObligationOfOtherEvidence ObligationId
    | LocationOfOtherEvidence LocationId
    | RegulationEvidenceNotFound (Id 'KEvidence)
    | BlankDetail
    | -- | 採用した規則のどれにもない前提への回答
      UnknownCondition Condition
    | DuplicateComplianceId ComplianceId
    | ComplianceNotFound ComplianceId
    | -- | 置き換える評価が、その証憑の最新の評価でない
      SupersededNotLatest ComplianceId
    deriving stock (Data, Eq, Generic, Show)
