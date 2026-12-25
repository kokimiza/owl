-- | 相手方の返済予定表の記録（FR-SCH-003、PS9）。計算と違っていても、金額を書き換えずに記録する。
module Application.Command.Contract.StateCounterpartySchedule
    ( stateCounterpartySchedule
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.StateCounterpartySchedule
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract, resolveEvidence)
import Domain.Book (BookCommand (..), BookState, bookContracts, bookEvidence)
import Domain.Contract (ContractCommand (..), contractTerms, findContract, nextScheduleNumber)
import Domain.Contract.CounterpartySchedule (CounterpartySchedule (..), StatedPayment (..))
import Domain.Shared.Money (Currency (JPY), Money (..))


stateCounterpartySchedule
    :: CommandEnv
    -> BookState
    -> StateCounterpartyScheduleRequest
    -> Either AppError (Committed StateCounterpartyScheduleResponse)
stateCounterpartySchedule env state request = do
    (contract, evidence) <-
        requested
            ( (,)
                <$> resolved (resolveContract contracts (csContract request))
                <*> resolved (resolveEvidence (bookEvidence state) (csEvidence request))
            )
    let
        schedule = CounterpartySchedule (csMadeOn request) evidence (payment <$> csPayments request)
        number = maybe 1 nextScheduleNumber (findContract contract contracts >>= contractTerms)
    committed <-
        commitCommands env state (WriteContract (StateCounterpartySchedule contract schedule) :| [])
    pure . respond committed $ \s ->
        StateCounterpartyScheduleResponse (displayContractIn (bookContracts s) contract) number
    where
        contracts = bookContracts state
        yen = Money JPY
        payment p =
            StatedPayment {
                statedNumber = spNumber p
                , statedDueOn = spDueOn p
                , statedPrincipal = yen (spPrincipal p)
                , statedInterest = yen (spInterest p)
                , statedRemaining = yen <$> spRemaining p
                }
