-- | 税務判定の文脈と失敗。
module Domain.Tax.Context
    ( TaxContext (..)
    , TaxError (..)
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.LegalRule (Condition, RuleSet, RuleSetVersion)
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (RoundingMethod)
import Domain.Shared.Ref (EntityRef)
import Domain.Tax.Assessment
import Domain.Tax.Registration (RegistrationCheckId)
import Domain.Taxpayer (ConsumptionTaxMethod (..), PeriodProfile (..), TaxPeriodId)


data TaxContext = TaxContext {
    subjectExists :: EntityRef -> Bool
    , evidenceExists :: Id 'KEvidence -> Bool
    , profileOf :: TaxPeriodId -> Maybe PeriodProfile
    , ruleSetOf :: RuleSetVersion -> Maybe RuleSet
    , counterpartyExists :: CounterpartyId -> Bool
    , methodOf :: TaxPeriodId -> Maybe ConsumptionTaxMethod
    -- ^ 課税期間の計算方式。未記録なら 'Nothing'（控除判定は要確認）
    , roundingFor :: TaxPeriodId -> RoundingMethod
    }


data TaxError
    = DuplicateTaxAssessmentId TaxAssessmentId
    | TaxAssessmentNotFound TaxAssessmentId
    | AssessmentAlreadySuperseded TaxAssessmentId
    | DifferentSubject TaxAssessmentId
    | SubjectNotFound EntityRef
    | EvidenceNotFound (Id 'KEvidence)
    | TaxPeriodNotFound TaxPeriodId
    | RuleSetNotAdopted RuleSetVersion
    | InvalidTaxRate
    | -- | 課税でない区分に税率・税額がある、または課税なのに税率が 0
      ContradictsCategory TaxCategory
    | -- | 規則にない前提への回答と、その規則の前提
      UnknownCondition Condition [Condition]
    | InvalidAmount
    | MissingCounterparty
    | MissingTransactionDay
    | TransactionDayOutsidePeriod Day
    | CounterpartyNotFound CounterpartyId
    | BlankRegistrationSource
    | InvalidRegistrationPeriod
    | DuplicateRegistrationCheckId RegistrationCheckId
    deriving stock (Data, Eq, Generic, Show)
