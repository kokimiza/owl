-- | 税務判定（集約の子）。根拠の規則・前提への回答・控除の評価を持つ（設計書 6.16）。
module Domain.Tax.Assessment
    ( TaxAssessmentId
    , TaxCategory (..)
    , DeductionEligibility (..)
    , TaxBasis (..)
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxAssessment (..)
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
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)

import Domain.LegalRule
    ( Condition
    , LegalRuleRef (..)
    , ReviewStatus (..)
    , RuleGap (..)
    , RuleId
    , RuleSetVersion
    )
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..), RoundingResult)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef)
import Domain.Tax.Registration (RegistrationStanding (..))
import Domain.Taxpayer (TaxPeriodId)


type TaxAssessmentId = Id 'KTaxAssessment


-- | 消費税の課税区分。
data TaxCategory = Taxable | NonTaxable | NotSubjectToTax | ExportExempt
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


{- | 仕入税額控除の判定（FR-TAX-012・013）。
'DeductionPartial' は経過措置の実効割合（上限で割った分を含む）と控除額。
分からないものは 'DeductionNeedsReview' にし、理由を持つ。
-}
data DeductionEligibility
    = DeductionNotEvaluated
    | DeductionEligible Money
    | DeductionPartial Rational Money
    | DeductionNotEligible
    | DeductionNeedsReview [Text]
    | -- | 簡易課税・2割／3割特例・免税事業者など、個別の控除判定の対象でない
      DeductionNotApplicable
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の根拠となった規則。規則を選べなければその理由を持ち、判定は要確認になる。
data TaxBasis = RuleBasis LegalRuleRef | NoRuleBasis RuleGap
    deriving stock (Data, Eq, Generic, Show)


-- | 判定の内容。金額は書類の記載事項や利用者の判断から与える。
data TaxAssessmentInput = TaxAssessmentInput {
    taxSubject :: EntityRef
    , taxPeriod :: TaxPeriodId
    , taxEvidence :: [Id 'KEvidence]
    , taxCategory :: TaxCategory
    , taxRate :: Maybe Rational
    , taxableAmount :: Maybe Money
    , taxAmount :: Maybe Money
    , taxRule :: RuleId
    -- ^ 判定に使う規則
    , taxCounterparty :: Maybe CounterpartyId
    -- ^ 仕入先（仕入税額控除の判定で要る）
    , taxTransactionDay :: Maybe Day
    -- ^ 課税仕入れを行った日（同上）
    , taxSupplierTotal :: Maybe Money
    -- ^ その年又は事業年度における、同じ相手からの経過措置対象の課税仕入れの税込合計（今回分を含む）
    , taxAmountIncludedTotal :: Maybe Money
    -- ^ 今回の課税仕入れの税込金額
    , taxAnswers :: Maybe (Map Condition Bool)
    -- ^ 規則の前提への回答。未回答は要確認、否認は控除不可
    }
    deriving stock (Data, Eq, Generic, Show)


data TaxAssessmentStatus = CurrentAssessment | Superseded TaxAssessmentId Reason
    deriving stock (Data, Eq, Generic, Show)


-- | 評価していない項目は 'Nothing' で、評価した結果と区別する。
data TaxAssessment = TaxAssessment {
    storedId :: TaxAssessmentId
    , storedInput :: TaxAssessmentInput
    , storedBasis :: TaxBasis
    , storedOpenConditions :: [Condition]
    -- ^ 判定に使った規則の前提のうち、満たすと答えていないもの（未回答と否認）
    , storedRules :: RuleSetVersion
    , storedEvaluatedAt :: UTCTime
    , storedStatus :: TaxAssessmentStatus
    , storedDeduction :: Maybe DeductionEligibility
    , storedDeductionRules :: Maybe [LegalRuleRef]
    , storedRegistration :: Maybe RegistrationStanding
    , storedCalculation :: Maybe RoundingResult
    }
    deriving stock (Data, Eq, Generic, Show)


taxAssessmentId :: TaxAssessment -> TaxAssessmentId
taxAssessmentId = storedId


taxAssessmentInput :: TaxAssessment -> TaxAssessmentInput
taxAssessmentInput = storedInput


taxAssessmentBasis :: TaxAssessment -> TaxBasis
taxAssessmentBasis = storedBasis


-- | 規則の前提のうち、満たすと答えていないもの（未回答と否認）。残っていれば、規則が当てはまるとは判定しない。
taxAssessmentOpenConditions :: TaxAssessment -> [Condition]
taxAssessmentOpenConditions = storedOpenConditions


-- | 判定に使った規則の組の版（過去の判定はこの版で再現する）。
taxAssessmentRules :: TaxAssessment -> RuleSetVersion
taxAssessmentRules = storedRules


taxAssessmentEvaluatedAt :: TaxAssessment -> UTCTime
taxAssessmentEvaluatedAt = storedEvaluatedAt


taxAssessmentStatus :: TaxAssessment -> TaxAssessmentStatus
taxAssessmentStatus = storedStatus


taxAssessmentDeduction :: TaxAssessment -> DeductionEligibility
taxAssessmentDeduction = fromMaybe DeductionNotEvaluated . storedDeduction


-- | 控除判定に使った規則（版・確認状態つき）。
taxAssessmentDeductionRules :: TaxAssessment -> [LegalRuleRef]
taxAssessmentDeductionRules = fromMaybe [] . storedDeductionRules


-- | 判定に用いた取引時点の登録状況。
taxAssessmentRegistration :: TaxAssessment -> Maybe RegistrationStanding
taxAssessmentRegistration = storedRegistration


-- | 丸め前の値・結果・方式（経過措置の計算で記録する）。
taxAssessmentCalculation :: TaxAssessment -> Maybe RoundingResult
taxAssessmentCalculation = storedCalculation


-- | 規則を選べない、規則の前提を満たすと答えていない、下書きの規則による、または控除が要確認の判定は要確認。
needsReview :: TaxAssessment -> Bool
needsReview t =
    basisNeedsReview
        || not (null (taxAssessmentOpenConditions t))
        || deductionNeedsReview
        || any draftRef (taxAssessmentDeductionRules t)
    where
        basisNeedsReview = case storedBasis t of
            RuleBasis (LegalRuleRef _ _ PrimarySourceChecked) -> False
            _ -> True
        deductionNeedsReview = case taxAssessmentDeduction t of
            DeductionNeedsReview _ -> True
            _ -> False
        draftRef (LegalRuleRef _ _ reviewStatus) = reviewStatus /= PrimarySourceChecked
