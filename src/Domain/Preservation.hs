{- | 法定保存（設計書 6.20, FR-PRS-*・FR-ETX-*・FR-RET-*）の集約。

保存すべきこと（保存義務、"Domain.Preservation.Obligation"）、実際に行ったこと（保存措置、"Domain.Preservation.Measure"）、
ファイルの所在（"Domain.Storage"）を分けて持つ。評価（"Domain.Preservation.Compliance"）は規則（6.19）と
納税者の属性（6.18）から純粋関数で行い、結果と根拠を追記する。

* 期限を過ぎても自動で削除しない。削除できるかは 'releaseBlockers' で評価し直す（FR-RET-004）
* 評価は追記する。規則の版を足しても、記録した評価は変わらない（6.19.4）

集約と状態の構成子は公開しない。
-}
module Domain.Preservation
    ( module Domain.Preservation.Retention
    , module Domain.Preservation.Classification
    , module Domain.Preservation.Obligation
    , module Domain.Preservation.Measure
    , module Domain.Preservation.Practice
    , module Domain.Preservation.Compliance
    , ReleaseBlocker (..)
    , BooksRetention (..)
    , booksRetention
    , releaseBlockers
    , runningObligations
    , PreservationState
    , emptyPreservation
    , findClassification
    , classificationHistory
    , findObligation
    , findObligationsOf
    , findRecordsOf
    , findDeclaration
    , findAssessment
    , findAssessmentsOf
    , allClassifications
    , allObligations
    , allPreservationRecords
    , allDeclarations
    , allComplianceAssessments
    , Evaluation (..)
    , evaluateCompliance
    , Premises (..)
    , receiveAssessment
    , EvidenceFacts (..)
    , PreservationContext (..)
    , PreservationCommand (..)
    , PreservationEvent (..)
    , PreservationError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import Data.Time.Clock (NominalDiffTime, UTCTime)
import GHC.Generics (Generic)

import Domain.Preservation.AssessmentService
import Domain.Preservation.Classification
import Domain.Preservation.Compliance
import Domain.Preservation.Context
import Domain.Preservation.Error
import Domain.Preservation.Measure
import Domain.Preservation.Obligation
import Domain.Preservation.ObligationService
import Domain.Preservation.Practice
import Domain.Preservation.Retention
import Domain.Preservation.RetentionService
import Domain.Preservation.State
import Domain.Shared.DateRange (DateRange)
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Storage (VerificationResult (..))
import Domain.Taxpayer (TaxPeriodId)


data PreservationCommand
    = -- | 'Nothing' なら取得経路から判定し、'Just' なら利用者の分類
      ClassifyEvidence (Id 'KEvidence) (Maybe (PreservationProfile, Reason))
    | EstablishObligation ObligationId (Id 'KEvidence) TaxPeriodId ObligationInput
    | RecalculateRetention ObligationId Reason
    | -- | 評価し直す日
      ReleaseObligation ObligationId Reason Day
    | RecordInspectionExport DateRange (Id 'KEvidence) VerificationResult PreservationRecord
    | RecordPreservation PreservationRecord
    | DeclarePractice TaxPeriodId PracticeDeclaration
    | -- | 評価の時刻・確認を新しいとみなす長さ・置き換える評価
      AssessCompliance ComplianceId (Id 'KEvidence) UTCTime NominalDiffTime (Maybe ComplianceId)
    deriving stock (Data, Eq, Generic, Show)


decide
    :: PreservationContext
    -> PreservationCommand
    -> PreservationState
    -> Either [PreservationError] [PreservationEvent]
decide context command state = case command of
    ClassifyEvidence e requested -> classifyEvidence context e requested state
    EstablishObligation i e period input -> establishObligationFor context i e period input state
    RecalculateRetention i r -> recalculateRetention context i r state
    ReleaseObligation i r today -> releaseExpired context i r today state
    RecordInspectionExport period e result record -> recordInspectionExport context period e result record state
    RecordPreservation record -> recordPreservation context record state
    DeclarePractice period declaration -> declarePractice context period declaration
    AssessCompliance i e at freshness supersedes -> recordAssessment context i e at freshness supersedes state
