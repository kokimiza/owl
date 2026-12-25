-- | 契約の登録・変更・終了と、証憑の結び付けの判断。
module Domain.Contract.Lifecycle
    ( registerContract
    , changeContract
    , terminateContract
    , linkContractEvidence
    , unlinkContractEvidence
    )
where

import Data.Maybe (isNothing)
import Data.Time.Calendar (Day)

import Domain.Contract.Content
import Domain.Contract.Context
import Domain.Contract.Record
import Domain.Contract.State
import Domain.Shared.Id
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (check, toEither)


registerContract
    :: ContractContext
    -> ContractId
    -> ContractInput
    -> ContractState
    -> Either [ContractError] ContractEvent
registerContract context i input state =
    ContractRegistered i input
        <$ toEither
            (check (isNothing (findContract i state)) (DuplicateContractId i) *> validateInput context input)


changeContract
    :: ContractContext
    -> ContractId
    -> ContractInput
    -> Reason
    -> ContractState
    -> Either [ContractError] ContractEvent
changeContract context i input r state = do
    c <- requireContract i state
    ContractChanged i input r
        <$ toEither
            ( validateInput context input
                *> check (maybe True (contractStartsOn input <) (terminatedOn c)) InvalidContractDates
                *> check (isNothing (contractTerms c) || isNothing (contractPayment input)) (PaymentStatedTwice i)
            )


terminateContract
    :: ContractId -> Day -> Reason -> ContractState -> Either [ContractError] ContractEvent
terminateContract i day r state = do
    c <- requireContract i state
    ContractTerminated i day r
        <$ toEither
            ( check (isNothing (terminatedOn c)) (ContractAlreadyTerminated i)
                *> check (contractStartsOn (contractContent c) <= day) InvalidContractDates
            )


linkContractEvidence
    :: ContractContext
    -> ContractId
    -> Id 'KEvidence
    -> Reason
    -> ContractState
    -> Either [ContractError] ContractEvent
linkContractEvidence context i evidence r state = do
    c <- requireContract i state
    ContractEvidenceLinked i evidence r
        <$ toEither
            ( check (evidenceExists context evidence) (ContractEvidenceNotFound evidence)
                *> check (evidence `notElem` contractEvidence c) (ContractEvidenceAlreadyLinked i evidence)
            )


unlinkContractEvidence
    :: ContractId -> Id 'KEvidence -> Reason -> ContractState -> Either [ContractError] ContractEvent
unlinkContractEvidence i evidence r state = do
    c <- requireContract i state
    ContractEvidenceUnlinked i evidence r
        <$ toEither (check (evidence `elem` contractEvidence c) (ContractEvidenceNotLinked i evidence))
