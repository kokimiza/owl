-- | 誤って記録した期間配分の取消（FR-SCH-008）。記録は理由とともに残る。
module Application.Command.Contract.RetractApportionment
    ( retractApportionment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.RetractApportionment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


retractApportionment
    :: CommandEnv
    -> BookState
    -> RetractApportionmentRequest
    -> Either AppError (Committed RetractApportionmentResponse)
retractApportionment env state request = do
    (contract, reason) <-
        requested
            ( (,)
                <$> resolved (resolveContract (bookContracts state) (raContract request))
                <*> resolved (resolveReason "reason" (raReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (RetractApportionment contract (raNumber request) reason) :| [])
    pure . respond committed $ \s ->
        RetractApportionmentResponse (displayContractIn (bookContracts s) contract) (raNumber request)
