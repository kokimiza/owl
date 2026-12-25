-- | 税務判定の作成と置き換え。納税者の属性・規則の組・登録の確認を読む。
module Domain.Tax.AssessmentService
    ( assessTreatment
    , assessInputCredit
    , supersede
    )
where

import Data.Foldable (traverse_)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.LegalRule
    ( LegalRule (..)
    , RuleSet
    , Subject (..)
    , ruleRef
    , ruleSetRules
    , selectRuleOverlapping
    , unknownConditions
    )
import Domain.Shared.DateRange (containsDay, rangeEnd, rangeStart)
import Domain.Shared.Money (Currency (..), Money (..), minor)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)
import Domain.Tax.Assessment
import Domain.Tax.Context
import Domain.Tax.InputCredit
import Domain.Tax.State
import Domain.Taxpayer (PeriodProfile (..))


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
        ( TaxAssessment
            i
            input
            (either NoRuleBasis (RuleBasis . ruleRef) chosen)
            [c | Right rule <- [chosen], c <- preconditions rule, Map.lookup c answered /= Just True]
            (profileRules profile)
            at
            CurrentAssessment
            (Just DeductionNotEvaluated)
            (Just [])
            Nothing
            Nothing
        )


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
            *> check (containsDay (profileRange profile) day) (TransactionDayOutsidePeriod day)
    let
        standing = registrationStandingOn day counterparty state
        (deduction, refs, basis, calculation) = evaluateCredit context set profile input day standing
    pure
        ( TaxAssessment
            i
            input
            basis
            [] -- 控除の評価は、前提への回答を控除の結果（要確認・控除不可）に反映する
            (profileRules profile)
            at
            CurrentAssessment
            (Just deduction)
            (Just refs)
            (Just standing)
            calculation
        )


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
    profile <-
        maybe (Left [TaxPeriodNotFound (taxPeriod input)]) Right (profileOf context (taxPeriod input))
    set <-
        maybe
            (Left [RuleSetNotAdopted (profileRules profile)])
            Right
            (ruleSetOf context (profileRules profile))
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
