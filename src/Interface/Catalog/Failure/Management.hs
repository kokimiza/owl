{-# LANGUAGE TemplateHaskell #-}

{- | 文言：定期取引の規則による拒否（11.5、6.24.3）。
文言の正本は @messages/failure/management/@ の JSON 定義。
-}
module Interface.Catalog.Failure.Management
    ( managementExplanation
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Domain.Management (ManagementError (..))
import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.Id (displayId)
import Interface.Catalog.Failure (Explanation (..), FailureLabels (..))
import Interface.Catalog.Failure.Rule (findRuleCode)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/failure/management"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | @name@ は拒否した規則の名前（構成子）で、付録 D のコードを引く。固有の文言がなければ 'Nothing'。
managementExplanation :: Language -> FailureLabels -> Text -> ManagementError -> Maybe Explanation
managementExplanation lang labels name = \case
    OccurrenceAlreadyDrafted occ i ->
        explained
            ( occurrenceAlreadyDraftedWhat locale (dayOf occ) (entryLabel labels i)
            , occurrenceAlreadyDraftedWhy locale
            , occurrenceAlreadyDraftedFix locale (entryLabel labels i)
            )
    BlankRecurringDescription ->
        explained
            ( blankRecurringDescriptionWhat locale
            , blankRecurringDescriptionWhy locale
            , blankRecurringDescriptionFix locale
            )
    InvalidRecurringDates ->
        explained
            (invalidRecurringDatesWhat locale, invalidRecurringDatesWhy locale, invalidRecurringDatesFix locale)
    InvalidSchedule -> explained (invalidScheduleWhat locale, invalidScheduleWhy locale, invalidScheduleFix locale)
    RecurringOneSided ->
        explained (recurringOneSidedWhat locale, recurringOneSidedWhy locale, recurringOneSidedFix locale)
    RecurringAmountsUnbalanced on ->
        explained
            ( recurringAmountsUnbalancedWhat locale (T.show on)
            , recurringAmountsUnbalancedWhy locale
            , recurringAmountsUnbalancedFix locale
            )
    RecurringLineUnknown n ->
        explained
            (recurringLineUnknownWhat locale n, recurringLineUnknownWhy locale, recurringLineUnknownFix locale)
    RecurringLineDuplicated n ->
        explained
            ( recurringLineDuplicatedWhat locale n
            , recurringLineDuplicatedWhy locale
            , recurringLineDuplicatedFix locale
            )
    MissingTemplateAmount n ->
        explained
            ( missingTemplateAmountWhat locale n
            , missingTemplateAmountWhy locale
            , missingTemplateAmountFix locale
            )
    TemplateUnavailable i ->
        explained
            ( templateUnavailableWhat locale (displayId i)
            , templateUnavailableWhy locale
            , templateUnavailableFix locale
            )
    RecurringNotFound i ->
        explained
            ( recurringNotFoundWhat locale (displayId i)
            , recurringNotFoundWhy locale
            , recurringNotFoundFix locale
            )
    RecurringAlreadyStopped i ->
        explained
            ( recurringAlreadyStoppedWhat locale (displayId i)
            , recurringAlreadyStoppedWhy locale
            , recurringAlreadyStoppedFix locale
            )
    OccurrenceAfterStop occ stop ->
        explained
            ( occurrenceAfterStopWhat locale (dayOf occ)
            , occurrenceAfterStopWhy locale (T.show stop)
            , occurrenceAfterStopFix locale
            )
    NotOccurrenceDay occ ->
        explained
            (notOccurrenceDayWhat locale (dayOf occ), notOccurrenceDayWhy locale, notOccurrenceDayFix locale)
    DuplicateRecurringId i ->
        explained
            ( duplicateRecurringIdWhat locale (displayId i)
            , duplicateRecurringIdWhy locale
            , duplicateRecurringIdFix locale
            )
    ReversalPlanMissing i ->
        explained
            ( reversalPlanMissingWhat locale (entryLabel labels i)
            , reversalPlanMissingWhy locale
            , reversalPlanMissingFix locale
            )
    ReversalEntryNotFound i ->
        explained
            ( reversalEntryNotFoundWhat locale (entryLabel labels i)
            , reversalEntryNotFoundWhy locale
            , reversalEntryNotFoundFix locale
            )
    ReversalEntryNotPosted i ->
        explained
            ( reversalEntryNotPostedWhat locale (entryLabel labels i)
            , reversalEntryNotPostedWhy locale
            , reversalEntryNotPostedFix locale (entryLabel labels i)
            )
    ReversalAlreadyWithdrawn i ->
        explained
            ( reversalAlreadyWithdrawnWhat locale (entryLabel labels i)
            , reversalAlreadyWithdrawnWhy locale
            , reversalAlreadyWithdrawnFix locale
            )
    ReversalNotDue i on ->
        explained
            ( reversalNotDueWhat locale (T.show on) (entryLabel labels i)
            , reversalNotDueWhy locale
            , reversalNotDueFix locale (T.show on)
            )
    ReversalPeriodNotOpen i on ->
        explained
            ( reversalPeriodNotOpenWhat locale (T.show on) (entryLabel labels i)
            , reversalPeriodNotOpenWhy locale
            , reversalPeriodNotOpenFix locale
            )
    ReversalAlreadyDrafted i existing ->
        explained
            ( reversalAlreadyDraftedWhat locale (entryLabel labels i) (entryLabel labels existing)
            , reversalAlreadyDraftedWhy locale
            , reversalAlreadyDraftedFix locale (entryLabel labels existing)
            )
    _ -> Nothing
    where
        locale = localeOf lang
        dayOf = T.show . occurrenceDay
        explained (what, why, fix) = (\(code, _) -> Explanation code what why fix) <$> findRuleCode name
