-- | 繰上返済の記録（FR-SCH-005）。その日までの利息をいつ払うかは、繰上返済ごとに記録する（DEC-045）。
module Application.Command.Contract.RecordPrepayment
    ( recordPrepayment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.RecordPrepayment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveAmount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))
import Domain.Contract.Schedule (Prepayment (..), PrepaymentEffect (..))


recordPrepayment
    :: CommandEnv
    -> BookState
    -> RecordPrepaymentRequest
    -> Either AppError (Committed RecordPrepaymentResponse)
recordPrepayment env state request = do
    (contract, amount, effect, reason) <-
        requested
            ( (,,,)
                <$> resolved (resolveContract (bookContracts state) (rpContract request))
                <*> resolved (resolveAmount (rpAmount request))
                <*> maybe (pure KeepPayment) (fmap ReducePayment . resolved . resolveAmount) (rpReducedPayment request)
                <*> resolved (resolveReason "reason" (rpReason request))
            )
    let
        prepayment = Prepayment amount effect (rpInterest request)
    committed <-
        commitCommands
            env
            state
            (WriteContract (RecordPrepayment contract (rpPaidOn request) prepayment reason) :| [])
    pure
        (respond committed (\s -> RecordPrepaymentResponse (displayContractIn (bookContracts s) contract)))
