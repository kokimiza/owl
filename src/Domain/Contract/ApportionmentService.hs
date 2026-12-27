-- | 前払い・前受けなどの金額を、期間に按分する約束の判断。
module Domain.Contract.ApportionmentService
    ( apportionAmount
    , endContractApportionment
    , cancelApportionment
    )
where

import Data.Bifunctor (first)
import Data.Foldable (find, traverse_)
import Data.Time.Calendar (Day)

import Domain.Contract.Apportionment
import Domain.Contract.Content
import Domain.Contract.Context
import Domain.Contract.Record
import Domain.Contract.State
import Domain.Shared.DateRange (rangeStart)
import Domain.Shared.Money (Money (..))
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


-- | 終わった契約の後の期間には按分しない。
apportionAmount
    :: ContractContext
    -> ContractId
    -> ApportionmentTerms
    -> ContractState
    -> Either [ContractError] ContractEvent
apportionAmount context i terms state = do
    c <- requireContract i state
    AmountApportioned i (nextApportionmentNumber c) terms
        <$ toEither
            ( check
                ( contractOccasion context == Receiving
                    || maybe True (rangeStart (servicePeriod terms) <) (terminatedOn c)
                )
                (ContractAlreadyTerminated i)
                *> traverse_ (check False . ApportionmentRejected) (validateApportionment terms)
            )


endContractApportionment
    :: ContractId -> Int -> Day -> Money -> Reason -> ContractState -> Either [ContractError] ContractEvent
endContractApportionment i n on refund r state =
    ApportionmentEnded i n on refund r <$ changing i n (endApportionment on refund r) state


cancelApportionment
    :: ContractId -> Int -> Reason -> ContractState -> Either [ContractError] ContractEvent
cancelApportionment i n r state = ApportionmentCancelled i n r <$ changing i n (retractApportionment r) state


changing
    :: ContractId
    -> Int
    -> (Apportionment -> Either [ApportionmentError] a)
    -> ContractState
    -> Either [ContractError] a
changing i n change state = do
    c <- requireContract i state
    first (map ApportionmentRejected) $
        maybe
            (Left [NoSuchApportionment n])
            change
            (find ((== n) . apportionmentNumber) (contractApportionments c))
