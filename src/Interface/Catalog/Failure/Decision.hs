{-# LANGUAGE TemplateHaskell #-}

{- | 文言：会計判断の規則による拒否（11.5、6.7・6.17）。
文言の正本は @messages/failure/decision/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Decision (decisionExplanation) where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Decision (DecisionError (..))
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Id (displayId, displayPolicyRef)
import Domain.Shared.Ref (displayRef)
import Interface.Catalog.Failure (Explanation (..), FailureLabels (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/decision"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


{- | 会計判断の規則による拒否の説明。@name@ は拒否した規則の名前（構成子）で、付録 D のコードを引く。
仕訳の規則による拒否は、仕訳の説明に任せて 'Nothing'。
-}
decisionExplanation :: Language -> FailureLabels -> Text -> DecisionError -> Maybe Explanation
decisionExplanation lang labels name problem = do
    (what, why, fix) <- textOf lang labels problem
    (code, _) <- findRuleCode name
    pure (Explanation code what why fix)


textOf :: Language -> FailureLabels -> DecisionError -> Maybe (Text, Text, Text)
textOf lang labels = \case
    DuplicateDecisionId _ -> Just (duplicateDecisionWhat locale, duplicateDecisionWhy locale, duplicateDecisionFix locale)
    DecisionNotFound i ->
        Just
            (decisionNotFoundWhat locale (displayId i), decisionNotFoundWhy locale, decisionNotFoundFix locale)
    DecisionNotProposed i -> Just (notProposedWhat locale (displayId i), notProposedWhy locale, notProposedFix locale)
    DecisionNotConfirmed i ->
        Just
            ( notConfirmedWhat locale (displayId i)
            , notConfirmedWhy locale
            , notConfirmedFix locale (displayId i)
            )
    DecisionSubjectUnavailable ref ->
        Just
            ( subjectUnavailableWhat locale (displayRef ref)
            , subjectUnavailableWhy locale
            , subjectUnavailableFix locale (displayRef ref)
            )
    ManualDecisionRequired -> Just (manualRequiredWhat locale, manualRequiredWhy locale, manualRequiredFix locale)
    DecisionReasonRequired -> Just (reasonRequiredWhat locale, reasonRequiredWhy locale, reasonRequiredFix locale)
    InvalidDecisionOutcome -> Just (invalidOutcomeWhat locale, invalidOutcomeWhy locale, invalidOutcomeFix locale)
    MissingJournalTarget -> Just (missingTargetWhat locale, missingTargetWhy locale, missingTargetFix locale)
    UnexpectedJournalTarget -> Just (unexpectedTargetWhat locale, unexpectedTargetWhy locale, unexpectedTargetFix locale)
    DecisionBasisChanged -> Just (basisChangedWhat locale, basisChangedWhy locale, basisChangedFix locale)
    ChangeCategoryRequired -> Just (categoryRequiredWhat locale, categoryRequiredWhy locale, categoryRequiredFix locale)
    ErrorAssessmentUnavailable i ->
        Just
            ( assessmentUnavailableWhat locale (displayId i)
            , assessmentUnavailableWhy locale
            , assessmentUnavailableFix locale (displayId i)
            )
    PolicyChangeMismatch version applied ->
        Just
            ( policyMismatchWhat
                locale
                (maybe (noPolicy locale) displayPolicyRef applied)
                (displayPolicyRef version)
            , policyMismatchWhy locale
            , policyMismatchFix locale
            )
    EstimateChangeOnKind _ -> Just (estimateOnKindWhat locale, estimateOnKindWhy locale, estimateOnKindFix locale)
    AmendmentRequiresPosting -> Just (amendmentPostingWhat locale, amendmentPostingWhy locale, amendmentPostingFix locale)
    PeriodEffectsWithoutRestatement ->
        Just
            ( effectsWithoutRestatementWhat locale
            , effectsWithoutRestatementWhy locale
            , effectsWithoutRestatementFix locale
            )
    UnknownEffectYear y -> Just (unknownYearWhat locale (yearText y), unknownYearWhy locale, unknownYearFix locale)
    EffectYearNotPrior y -> Just (yearNotPriorWhat locale (yearText y), yearNotPriorWhy locale, yearNotPriorFix locale)
    UnknownEffectAccount a ->
        Just
            ( unknownAccountWhat locale (accountLabel labels a)
            , unknownAccountWhy locale
            , unknownAccountFix locale
            )
    UnbalancedPeriodEffects y ->
        Just
            ( unbalancedEffectsWhat locale (yearText y)
            , unbalancedEffectsWhy locale
            , unbalancedEffectsFix locale (yearText y)
            )
    PeriodEffectsDisagreeWithPostings a ->
        Just
            ( effectsDisagreeWhat locale (accountLabel labels a)
            , effectsDisagreeWhy locale
            , effectsDisagreeFix locale (accountLabel labels a)
            )
    EffectBeforeImpracticable y ->
        Just
            ( beforeImpracticableWhat locale (yearText y)
            , beforeImpracticableWhy locale
            , beforeImpracticableFix locale (yearText y)
            )
    DecisionPostingError _ -> Nothing
    where
        locale = localeOf lang
        yearText (FiscalYearId y) = y
