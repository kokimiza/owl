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
    , commandOf
    , decide
    , receive
    , supplierIn
    , applyEvent
    , outdatedAssessments
    )
where

import Data.Data (Data)
import Data.Foldable (find, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Domain.Master.Counterparty (CounterpartyId)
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


-- | 記録されたイベントから、記録した操作を組み立て直す。仕入先の登録の状況を持つ判定は、仕入税額控除の判定である。
commandOf :: TaxEvent -> TaxCommand
commandOf = \case
    TaxAssessed a
        | isJust (taxAssessmentRegistration a) -> given AssessInputCredit a
        | otherwise -> given AssessTax a
    TaxReassessed a previous r
        | isJust (taxAssessmentRegistration a) -> replacing ReassessInputCredit a previous r
        | otherwise -> replacing ReassessTax a previous r
    RegistrationChecked c -> CheckRegistration c
    where
        given build a = build (taxAssessmentId a) (taxAssessmentInput a) (taxAssessmentEvaluatedAt a)
        replacing build a previous =
            build (taxAssessmentId a) previous (taxAssessmentInput a) (taxAssessmentEvaluatedAt a)


decide :: TaxContext -> TaxCommand -> TaxState -> Either [TaxError] [TaxEvent]
decide context command state = fmap pure case command of
    AssessTax i input at -> TaxAssessed <$> assessTreatment context i input at state
    ReassessTax i previous input at r -> supersede previous input r state (assessTreatment context i input at state)
    CheckRegistration checkRecord -> checkRegistration context checkRecord state
    AssessInputCredit i input at -> TaxAssessed <$> assessInputCredit context i input at state
    ReassessInputCredit i previous input at r ->
        supersede previous input r state (assessInputCredit context i input at state)


{- | 届いた記録を判断し直す。

判定は、その時点の前提での計算の写しである。属性・計算方式・端数処理・登録の確認が並行して変わっても断らないよう、
見ていたかもしれない前提（@contexts@ と、登録のそれぞれの確認）のどれかで同じ記録になることを求める。
@knewChecks@ は、仕入先の登録の確認をすべて知っていたか。知っていれば、今の最新の確認で確かめる。
-}
receive
    :: Bool -> NonEmpty TaxContext -> TaxEvent -> TaxState -> Either [TaxError] [TaxEvent]
receive knewChecks contexts@(now :| _) event state =
    fromMaybe
        (again now state)
        (find (== Right [event]) [again context seen | context <- toList contexts, seen <- states])
    where
        again context = decide context (commandOf event)
        states = state : if knewChecks then [] else maybe [] (`withEachCheckOf` state) (supplierIn event)


-- | 仕入税額控除の判定なら、登録の状況を見た仕入先。
supplierIn :: TaxEvent -> Maybe CounterpartyId
supplierIn = \case
    TaxAssessed a -> taxCounterparty (taxAssessmentInput a)
    TaxReassessed a _ _ -> taxCounterparty (taxAssessmentInput a)
    RegistrationChecked _ -> Nothing
