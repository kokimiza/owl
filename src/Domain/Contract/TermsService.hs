-- | 返済の条件の合意・変更・繰上返済と、相手方の予定表の判断。
module Domain.Contract.TermsService
    ( agreeTerms
    , copyInterestConvention
    , amendTerms
    , recordPrepayment
    , stateCounterpartySchedule
    , withdrawCounterpartySchedule
    )
where

import Data.Bifunctor (first)
import Data.Foldable (find, traverse_)
import Data.Maybe (isNothing, listToMaybe)
import Data.Time.Calendar (Day)

import Domain.Contract.Agreement
import Domain.Contract.Content
import Domain.Contract.Context
import Domain.Contract.CounterpartySchedule
import Domain.Contract.Record
import Domain.Contract.Schedule
import Domain.Contract.State
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


agreeTerms
    :: ContractContext
    -> ContractId
    -> FinancingTerms
    -> ContractState
    -> Either [ContractError] ContractEvent
agreeTerms context i terms state = do
    c <- requireContract i state
    ContractTermsAgreed i terms
        <$ toEither
            ( check (isNothing (contractTerms c)) (TermsAlreadyAgreed i)
                *> check (isNothing (contractPayment (contractContent c))) (PaymentStatedTwice i)
                *> check
                    (contractOccasion context == Receiving || isNothing (terminatedOn c))
                    (ContractAlreadyTerminated i)
                *> validateDerivable context terms []
            )


amendTerms
    :: ContractContext
    -> ContractId
    -> Day
    -> TermsChange
    -> Reason
    -> ContractState
    -> Either [ContractError] ContractEvent
amendTerms context i day changed r state =
    ContractTermsAmended i day changed r
        <$ amendable context i (RecordedAmendment (TermsAmended day changed) r) state


recordPrepayment
    :: ContractContext
    -> ContractId
    -> Day
    -> Prepayment
    -> Reason
    -> ContractState
    -> Either [ContractError] ContractEvent
recordPrepayment context i day prepayment r state =
    PrepaymentAgreed i day prepayment r
        <$ amendable context i (RecordedAmendment (PrincipalPrepaid day prepayment) r) state


{- | この変更を足しても、予定表を最後まで計算できる。

すぐ前と同じ変更は断る。同じ記録が二度届いたのか、二度行ったのかを、内容から見分けられないためである。
-}
amendable
    :: ContractContext -> ContractId -> RecordedAmendment -> ContractState -> Either [ContractError] ()
amendable context i added state = do
    (_, agreed) <- requireTerms i state
    toEither
        ( check
            (listToMaybe (reverse (agreedAmendments agreed)) /= Just added)
            (TermsRejected (AmendmentRepeated (effectiveOn (recordedAmendment added))))
            *> validateDerivable
                context
                (agreedTerms agreed)
                (amendmentsOf agreed <> [recordedAmendment added])
        )


-- | 相手方の予定表に置き換える。比べる相手は、置き換える前の計算した予定。
stateCounterpartySchedule
    :: ContractContext
    -> ContractId
    -> CounterpartySchedule
    -> ContractState
    -> Either [ContractError] ContractEvent
stateCounterpartySchedule context i schedule state = do
    (_, agreed) <- requireTerms i state
    planned <-
        first
            (map TermsRejected)
            (deriveSchedule (businessCalendar context) (agreedTerms agreed) (amendmentsOf agreed))
    CounterpartyScheduleStated i (nextScheduleNumber agreed) schedule
        <$ toEither
            ( check
                (evidenceExists context (scheduleEvidence schedule))
                (ContractEvidenceNotFound (scheduleEvidence schedule))
                *> traverse_
                    (check False . CounterpartyScheduleRejected)
                    (validateCounterpartySchedule planned schedule)
            )


withdrawCounterpartySchedule
    :: ContractId -> Int -> Reason -> ContractState -> Either [ContractError] ContractEvent
withdrawCounterpartySchedule i n r state = do
    (_, agreed) <- requireTerms i state
    case find ((== n) . recordedNumber) (counterpartySchedules agreed) of
        Nothing -> Left [CounterpartyScheduleRejected (NoSuchCounterpartySchedule n)]
        Just found
            | isNothing (withdrawnFor found) -> Right (CounterpartyScheduleWithdrawn i n r)
            | otherwise -> Left [CounterpartyScheduleRejected (CounterpartyScheduleAlreadyWithdrawn n)]


amendmentsOf :: AgreedTerms -> [Amendment]
amendmentsOf = map recordedAmendment . agreedAmendments


{- | 別の契約の、今の利息の計算の約束を写す。同じ取引先の契約からだけ写せる。
写した値は写した先の条件になり、元の契約の変更には追従しない（DEC-045）。
-}
copyInterestConvention
    :: ContractId -> ContractId -> ContractState -> Either ContractError InterestConvention
copyInterestConvention from to state = do
    source <- found from
    target <- found to
    agreed <- maybe (Left (TermsNotAgreed from)) Right (contractTerms source)
    case (counterpartyOf source, counterpartyOf target) of
        (Just a, Just b) | a == b -> Right (foldl' amended (interest (agreedTerms agreed)) (agreedAmendments agreed))
        _ -> Left (ConventionFromAnotherCounterparty from)
    where
        found i = maybe (Left (ContractNotFound i)) Right (findContract i state)
        counterpartyOf = contractCounterparty . contractContent
        amended convention recorded = case recordedAmendment recorded of
            TermsAmended _ (ChangeInterest count method) -> convention {dayCount = count, rounding = method}
            _ -> convention
