{- | 税務（設計書 6.16、FR-TAX-001〜004, 008, 010〜014）。

税務は財務会計から分けたコンテキストで、事実・仕訳・証憑・納税者を読むだけで、仕訳を生成しない（FR-TAX-001, FR-TAX-006）。
判定は、当時の課税期間の属性と、その課税期間に帳簿が採用した規則の組の版で行い、使った規則を記録する。
再評価は新しい判定として記録し、元の判定を 'Superseded' にして関係を残す（FR-TAX-014）。

仕入税額控除（FR-TAX-012・013）は、取引時点の登録状況（FR-TAX-010）で分ける。
登録済みなら適格請求書等保存方式、未登録なら経過措置の割合と上限を、規則のデータから読んで評価する。
登録状況・前提・計算方式が分からなければ要確認にし、控除できるとは判定しない。
'TaxAssessment' と 'TaxState' の構成子は公開しない。
-}
module Domain.Tax
    ( TaxAssessmentId
    , TaxCategory (..)
    , DeductionEligibility (..)
    , TaxBasis (..)
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxAssessment
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentBasis
    , taxAssessmentOpenConditions
    , taxAssessmentRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentStatus
    , taxAssessmentDeduction
    , taxAssessmentDeductionRules
    , taxAssessmentRegistration
    , taxAssessmentCalculation
    , needsReview
    , qualifiedInvoiceRule
    , transitionalRule
    , transitionalCapRule
    , TaxState
    , emptyTaxState
    , findTaxAssessment
    , findTaxAssessmentsOf
    , allTaxAssessments
    , allRegistrationChecks
    , findRegistrationChecksOf
    , registrationStandingOn
    , TaxContext (..)
    , TaxCommand (..)
    , TaxEvent (..)
    , TaxError (..)
    , decide
    , applyEvent
    , outdatedAssessments
    )
where

import Data.Data (Data)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Domain.Shared.Reason (Reason)
import Domain.Tax.Assessment
import Domain.Tax.AssessmentService
import Domain.Tax.Context
import Domain.Tax.InputCredit
import Domain.Tax.Registration (RegistrationCheck (..))
import Domain.Tax.RegistrationService
import Domain.Tax.State


data TaxCommand
    = AssessTax TaxAssessmentId TaxAssessmentInput UTCTime
    | ReassessTax TaxAssessmentId TaxAssessmentId TaxAssessmentInput UTCTime Reason
    | CheckRegistration RegistrationCheck
    | AssessInputCredit TaxAssessmentId TaxAssessmentInput UTCTime
    | ReassessInputCredit TaxAssessmentId TaxAssessmentId TaxAssessmentInput UTCTime Reason
    deriving stock (Data, Eq, Generic, Show)


decide :: TaxContext -> TaxCommand -> TaxState -> Either [TaxError] [TaxEvent]
decide context command state = fmap pure case command of
    AssessTax i input at -> TaxAssessed <$> assessTreatment context i input at state
    ReassessTax i previous input at r -> supersede previous input r state (assessTreatment context i input at state)
    CheckRegistration checkRecord -> checkRegistration context checkRecord state
    AssessInputCredit i input at -> TaxAssessed <$> assessInputCredit context i input at state
    ReassessInputCredit i previous input at r ->
        supersede previous input r state (assessInputCredit context i input at state)
