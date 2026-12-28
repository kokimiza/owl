-- | 仕入税額控除の評価。分からないものは要確認にする。
module Domain.Tax.InputCredit
    ( qualifiedInvoiceRule
    , transitionalRule
    , transitionalCapRule
    , evaluateCredit
    )
where

import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.LegalRule
    ( EffectivePeriod (..)
    , LegalRule (..)
    , LegalRuleRef (..)
    , RuleGap (..)
    , RuleId
    , RuleSet
    , RuleValue (..)
    , Subject (..)
    , constantRuleId
    , ruleRef
    , ruleSetRules
    , selectRule
    )
import Domain.Shared.DateRange (rangeStart)
import Domain.Shared.Money (Money (..), RoundingResult, calculateRounding, functionalMoney, minor)
import Domain.Tax.Assessment
import Domain.Tax.Context
import Domain.Tax.Registration (RegistrationStanding (..))
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , ConsumptionTaxStatus (..)
    , PeriodProfile (..)
    , isBusinessPeriod
    )


-- | 適格請求書等保存方式の控除の規則（消費税法第30条第7項）。
qualifiedInvoiceRule :: RuleId
qualifiedInvoiceRule = constantRuleId "consumption-tax.input-credit.qualified"


-- | 免税事業者等からの課税仕入れに係る経過措置の規則（平成28年改正法附則第52条・第53条）。
transitionalRule :: RuleId
transitionalRule = constantRuleId "consumption-tax.input-credit.transitional"


-- | 経過措置の相手別上限の規則（同上。課税期間の開始日で版を選ぶ）。
transitionalCapRule :: RuleId
transitionalCapRule = constantRuleId "consumption-tax.input-credit.transitional-cap"


-- | 仕入税額控除の評価。分からないものは要確認にし、控除できるとは判定しない。
evaluateCredit
    :: TaxContext
    -> RuleSet
    -> PeriodProfile
    -> TaxAssessmentInput
    -> Day
    -> RegistrationStanding
    -> (DeductionEligibility, [LegalRuleRef], TaxBasis, Maybe RoundingResult)
evaluateCredit context set profile input day standing
    | not (isBusinessPeriod profile) = review ["事業をしていない個人の課税期間なので、事業の規則では判定しない"]
    | profileConsumptionTax profile == ExemptBusiness = notApplicable
    | otherwise = case methodOf context (taxPeriod input) of
        Nothing -> review ["課税期間の計算方式が記録されていない"]
        Just SimplifiedTaxation -> notApplicable
        Just SpecialTwoTenths -> notApplicable
        Just SpecialThreeTenths -> notApplicable
        Just GeneralTaxation -> case taxAmount input of
            Nothing -> review ["仕入税額が記録されていない"]
            Just amount -> case standing of
                StandingUnknown -> review ["仕入先の登録状況が確認できていない"]
                StandingRegistered -> qualified amount
                StandingNotRegistered -> transitional amount
    where
        subject =
            Subject (Just (profileTaxpayerType profile)) Nothing Nothing (Just (profileConsumptionTax profile))
        answers = fromMaybe Map.empty (taxAnswers input)
        notApplicable = (DeductionNotApplicable, [], basisOf qualifiedInvoiceRule, Nothing)
        review notes = (DeductionNeedsReview notes, [], basisOf qualifiedInvoiceRule, Nothing)
        basisOf i = either NoRuleBasis (RuleBasis . ruleRef) (selectRule set i subject day)
        -- 前提への回答：否認があれば控除不可、未回答があれば要確認
        withPreconditions rule continue =
            let
                denied = [c | c <- preconditions rule, Map.lookup c answers == Just False]
                unanswered = [c | c <- preconditions rule, isNothing (Map.lookup c answers)]
            in
                if not (null denied)
                    then (DeductionNotEligible, [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
                    else
                        if not (null unanswered)
                            then
                                ( DeductionNeedsReview ["規則の前提への回答がない"]
                                , [ruleRef rule]
                                , RuleBasis (ruleRef rule)
                                , Nothing
                                )
                            else continue
        qualified amount = case selectRule set qualifiedInvoiceRule subject day of
            Left gap -> (DeductionNeedsReview ["適格請求書等保存方式の規則を選べない"], [], NoRuleBasis gap, Nothing)
            Right rule ->
                withPreconditions
                    rule
                    (DeductionEligible amount, [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
        transitional amount = case selectRule set transitionalRule subject day of
            Left gap
                | measureEnded -> (DeductionNotEligible, [], NoRuleBasis gap, Nothing)
                | otherwise ->
                    (DeductionNeedsReview ["経過措置の規則を選べない"], [], NoRuleBasis gap, Nothing)
            Right rule -> case value rule of
                Percentage rate ->
                    withPreconditions rule (capped rule rate amount)
                _ ->
                    ( DeductionNeedsReview ["経過措置の規則の値が割合でない"]
                    , [ruleRef rule]
                    , RuleBasis (ruleRef rule)
                    , Nothing
                    )
        -- 経過措置の全ての版が終わった後の取引は控除できない
        measureEnded =
            let
                versions = [r | r <- ruleSetRules set, ruleId r == transitionalRule]
            in
                not (null versions)
                    && all (\r -> maybe False (< day) (appliesUntil (effective r))) versions
        capped rule rate amount = case capFraction of
            Left note ->
                (DeductionNeedsReview [note], [ruleRef rule], RuleBasis (ruleRef rule), Nothing)
            Right (fraction, capRefs)
                | fraction <= 0 ->
                    (DeductionNotEligible, ruleRef rule : capRefs, RuleBasis (ruleRef rule), Nothing)
                | otherwise ->
                    let
                        effectiveRate = rate * fraction
                        (rounded, trace) =
                            calculateRounding
                                (roundingFor context (taxPeriod input))
                                (fromIntegral (minor amount) * effectiveRate)
                    in
                        ( DeductionPartial effectiveRate (functionalMoney rounded)
                        , ruleRef rule : capRefs
                        , RuleBasis (ruleRef rule)
                        , Just trace
                        )
        -- 上限のうち今回分が占める割合。上限の規則が課税期間の開始日に効いていなければ上限なし。
        capFraction :: Either Text (Rational, [LegalRuleRef])
        capFraction = case selectRule set transitionalCapRule subject (rangeStart (profileRange profile)) of
            Right capRule -> case value capRule of
                AmountCap limit -> case (taxSupplierTotal input, taxAmountIncludedTotal input) of
                    (Just total, Just included)
                        | minor included <= 0 || minor total < minor included ->
                            Left "相手別合計と今回分の税込金額が合わない"
                        | otherwise ->
                            Right
                                ( clamp
                                    ( (fromIntegral (minor limit) - fromIntegral (minor total - minor included))
                                        / fromIntegral (minor included)
                                    )
                                , [ruleRef capRule]
                                )
                    _ -> Left "上限の判定に要る相手別合計が記録されていない"
                _ -> Left "上限の規則の値が金額でない"
            Left (NoRuleFor _ _)
                | null capVersions -> Left "経過措置の上限の規則が規則の組にない"
                | rangeStart (profileRange profile) < minimum (map (appliesFrom . effective) capVersions) ->
                    Right (1, [])
                | otherwise -> Left "経過措置の上限の規則を選べない"
            Left _ -> Left "経過措置の上限の規則を選べない"
            where
                capVersions = [r | r <- ruleSetRules set, ruleId r == transitionalCapRule]
                clamp x = max 0 (min 1 x)
