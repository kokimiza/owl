-- | 条件と変更の検証。
module Domain.Contract.Schedule.Validation
    ( validateTerms
    , validateAmendments
    )
where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (toList)

import Domain.Contract.Schedule.DueDate
import Domain.Contract.Schedule.Line
import Domain.Contract.Schedule.Terms
import Domain.Shared.Validation (Validation, check, ok)


validateTerms :: BusinessCalendar -> FinancingTerms -> Validation [ScheduleError] ()
validateTerms calendar terms =
    validateRates
        *> validateDueDates (dueDates terms)
        *> check (all (> start) firstDates) FirstDueNotAfterOpening
        *> check (not (levelPayment && timing (interest terms) == InAdvance)) LevelPaymentInAdvance
    where
        start = openingOn (opening terms)
        firstDates =
            [ firstDueOn (dueDates terms)
            , fst (moveDueDate calendar (holidayRule (dueDates terms)) (firstDueOn (dueDates terms)))
            ]
        history = toList (rates terms)
        validateRates =
            traverse_ (\(day, rate) -> check (rate >= 0) (NegativeRate day)) history
                *> check (and (zipWith (<) (map fst history) (map fst (drop 1 history)))) RatesNotInOrder
                *> check (any ((<= start) . fst) history) NoRateAtOpening
        levelPayment = case repayment terms of
            LevelPayment _ -> True
            _ -> False


validateAmendments :: FinancingTerms -> [Amendment] -> Validation [ScheduleError] ()
validateAmendments terms amendments =
    traverse_ validateOne amendments
        *> traverse_
            ( \(earlier, later) -> check (effectiveOn earlier <= effectiveOn later) (AmendmentOutOfOrder (effectiveOn later))
            )
            (zip amendments (drop 1 amendments))
    where
        validateOne amendment =
            check (openingOn (opening terms) <= day) (AmendmentBeforeOpening day) *> case amendment of
                TermsAmended _ (ChangeRate rate) -> check (rate >= 0) (NegativeRate day)
                TermsAmended _ (ChangeDueDates rule) ->
                    validateDueDates rule *> check (day <= firstDueOn rule) (NewDueBeforeAmendment (firstDueOn rule))
                _ -> ok ()
            where
                day = effectiveOn amendment
