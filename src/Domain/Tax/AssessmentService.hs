-- | 税務判定の作成と置き換え。納税者の属性・規則の組・登録の確認を読む。
module Domain.Tax.AssessmentService
    ( assessTreatment
    , assessInputCredit
    , supersede
    , outdatedAssessments
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.LegalRule
    ( Condition
    , LegalRule (..)
    , LegalRuleRef
    , RuleSet
    , Subject (..)
    , ruleRef
    , ruleSetRules
    , selectRuleOverlapping
    , unknownConditions
    )
import Domain.Shared.DateRange (containsDay, rangeEnd, rangeStart)
import Domain.Shared.Money (Currency (..), Money (..), RoundingResult, minor)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, toEither)
import Domain.Tax.Assessment
import Domain.Tax.Context
import Domain.Tax.InputCredit
import Domain.Tax.Registration (RegistrationStanding)
import Domain.Tax.State
import Domain.Taxpayer (PeriodProfile (..), TaxPeriodId)


-- | 判定のうち、前提から計算する部分。
data Outcome = Outcome {
    outcomeBasis :: TaxBasis
    , outcomeOpenConditions :: [Condition]
    , outcomeDeduction :: DeductionEligibility
    , outcomeDeductionRules :: [LegalRuleRef]
    , outcomeCalculation :: Maybe RoundingResult
    }
    deriving stock Eq


-- | 課税区分の判定。選べた規則と、まだ答えのない前提を残す。
assessTreatment
    :: TaxContext
    -> TaxAssessmentId
    -> TaxAssessmentInput
    -> UTCTime
    -> TaxState
    -> Either [TaxError] TaxAssessment
assessTreatment context i input at state = do
    (profile, set) <- validateAssessment context i input state
    recordOutcome i input at profile Nothing <$> evaluateTreatment set profile input


-- | 仕入税額控除の判定。取引の日の仕入先の登録の状況で評価する。
assessInputCredit
    :: TaxContext
    -> TaxAssessmentId
    -> TaxAssessmentInput
    -> UTCTime
    -> TaxState
    -> Either [TaxError] TaxAssessment
assessInputCredit context i input at state = do
    (profile, set) <- validateAssessment context i input state
    counterparty <- maybe (Left [MissingCounterparty]) Right (taxCounterparty input)
    day <- maybe (Left [MissingTransactionDay]) Right (taxTransactionDay input)
    toEither $
        check (counterpartyExists context counterparty) (CounterpartyNotFound counterparty)
            *> validateTransactionDay profile day
    let
        standing = registrationStandingOn day counterparty state
    recordOutcome i input at profile (Just standing)
        <$> evaluateInputCredit context set profile input standing


recordOutcome
    :: TaxAssessmentId
    -> TaxAssessmentInput
    -> UTCTime
    -> PeriodProfile
    -> Maybe RegistrationStanding
    -> Outcome
    -> TaxAssessment
recordOutcome i input at profile standing outcome =
    TaxAssessment
        i
        input
        (outcomeBasis outcome)
        (outcomeOpenConditions outcome)
        (profileRules profile)
        at
        CurrentAssessment
        (Just (outcomeDeduction outcome))
        (Just (outcomeDeductionRules outcome))
        standing
        (outcomeCalculation outcome)


recordedOutcome :: TaxAssessment -> Outcome
recordedOutcome a =
    Outcome
        (taxAssessmentBasis a)
        (taxAssessmentOpenConditions a)
        (taxAssessmentDeduction a)
        (taxAssessmentDeductionRules a)
        (taxAssessmentCalculation a)


evaluateTreatment :: RuleSet -> PeriodProfile -> TaxAssessmentInput -> Either [TaxError] Outcome
evaluateTreatment set profile input = do
    let
        range = profileRange profile
        subject =
            Subject (Just (profileTaxpayerType profile)) Nothing Nothing (Just (profileConsumptionTax profile))
        chosen = selectRuleOverlapping set (taxRule input) subject (rangeStart range) (rangeEnd range)
        answered = fromMaybe Map.empty (taxAnswers input)
        -- 版を選べないときは、その規則のどの版にもない前提だけを断る
        sameRule = [rule | rule <- ruleSetRules set, ruleId rule == taxRule input]
        candidates = either (const sameRule) pure chosen
        known = Set.toList (foldMap (Set.fromList . preconditions) candidates)
    toEither
        (traverse_ (\c -> check False (UnknownCondition c known)) (unknownConditions candidates answered))
    pure
        ( Outcome
            (either NoRuleBasis (RuleBasis . ruleRef) chosen)
            [c | Right rule <- [chosen], c <- preconditions rule, Map.lookup c answered /= Just True]
            DeductionNotEvaluated
            []
            Nothing
        )


validateTransactionDay :: PeriodProfile -> Day -> Validation [TaxError] ()
validateTransactionDay profile day =
    check (containsDay (profileRange profile) day) (TransactionDayOutsidePeriod day)


evaluateInputCredit
    :: TaxContext
    -> RuleSet
    -> PeriodProfile
    -> TaxAssessmentInput
    -> RegistrationStanding
    -> Either [TaxError] Outcome
evaluateInputCredit context set profile input standing = do
    day <- maybe (Left [MissingTransactionDay]) Right (taxTransactionDay input)
    toEither (validateTransactionDay profile day)
    let
        (deduction, refs, basis, calculation) = evaluateCredit context set profile input day standing
    -- 控除の評価は、前提への回答を控除の結果（要確認・控除不可）に反映するので、残る前提を別に持たない
    pure (Outcome basis [] deduction refs calculation)


-- | 前の判定を、同じ対象の新しい判定に置き換える。
supersede
    :: TaxAssessmentId
    -> TaxAssessmentInput
    -> Reason
    -> TaxState
    -> Either [TaxError] TaxAssessment
    -> Either [TaxError] TaxEvent
supersede previous input r state assessed = do
    earlier <- maybe (Left [TaxAssessmentNotFound previous]) Right (findTaxAssessment previous state)
    toEither $
        check (taxAssessmentStatus earlier == CurrentAssessment) (AssessmentAlreadySuperseded previous)
            *> check (taxSubject (taxAssessmentInput earlier) == taxSubject input) (DifferentSubject previous)
    assessment <- assessed
    pure (TaxReassessed assessment previous r)


-- | どの判定にも共通の前提。課税期間の属性と、その期間に採用した規則の組を返す。
validateAssessment
    :: TaxContext
    -> TaxAssessmentId
    -> TaxAssessmentInput
    -> TaxState
    -> Either [TaxError] (PeriodProfile, RuleSet)
validateAssessment context i input state = do
    (profile, set) <- findPremises context (taxPeriod input)
    (profile, set)
        <$ toEither
            ( check (isNothing (findTaxAssessment i state)) (DuplicateTaxAssessmentId i)
                *> check (subjectExists context (taxSubject input)) (SubjectNotFound (taxSubject input))
                *> traverse_ (\e -> check (evidenceExists context e) (EvidenceNotFound e)) (taxEvidence input)
                *> check (all (\r -> 0 <= r && r <= 1) (taxRate input)) InvalidTaxRate
                *> check (agreesWithCategory input) (ContradictsCategory (taxCategory input))
                *> check (all inYen amounts) InvalidAmount
            )
    where
        amounts =
            catMaybes
                [taxableAmount input, taxAmount input, taxSupplierTotal input, taxAmountIncludedTotal input]
        inYen m = currency m == JPY


-- | 税率と税額が、課税区分と食い違わない。
agreesWithCategory :: TaxAssessmentInput -> Bool
agreesWithCategory input = case taxCategory input of
    Taxable -> taxRate input /= Just 0
    _ -> all (== 0) (taxRate input) && all ((== 0) . minor) (taxAmount input)


{- | 今の属性・計算方式で計算し直すと、結果の変わる判定（設計書 6.16.4）。置き換えた判定は除く。

判定は、その時点の前提での計算を写したもので、後から書き換えない。判定し直せば外れる。
-}
outdatedAssessments :: TaxContext -> TaxState -> [TaxAssessmentId]
outdatedAssessments context state =
    [ taxAssessmentId a
    | a <- allTaxAssessments state
    , taxAssessmentStatus a == CurrentAssessment
    , reevaluated a /= Right (recordedOutcome a)
    ]
    where
        reevaluated a = do
            let
                input = taxAssessmentInput a
            (profile, set) <- findPremises context (taxPeriod input)
            -- 仕入先の登録の状況は、判定したときに確かめたものを使う
            maybe
                (evaluateTreatment set profile input)
                (evaluateInputCredit context set profile input)
                (taxAssessmentRegistration a)


-- | 課税期間の今の属性と、その期間に採用した規則の組。
findPremises :: TaxContext -> TaxPeriodId -> Either [TaxError] (PeriodProfile, RuleSet)
findPremises context period = do
    profile <- maybe (Left [TaxPeriodNotFound period]) Right (profileOf context period)
    set <-
        maybe
            (Left [RuleSetNotAdopted (profileRules profile)])
            Right
            (ruleSetOf context (profileRules profile))
    pure (profile, set)
