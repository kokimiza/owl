-- | 途中の解約による期間配分の終わり（FR-SCH-008）。残額と返金額は別の値として残し、仕訳は作らない。
module Application.Command.Contract.EndApportionment
    ( endApportionment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.EndApportionment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))
import Domain.Shared.Money (Currency (JPY), Money (..))


endApportionment
    :: CommandEnv
    -> BookState
    -> EndApportionmentRequest
    -> Either AppError (Committed EndApportionmentResponse)
endApportionment env state request = do
    (contract, reason) <-
        requested
            ( (,)
                <$> resolved (resolveContract (bookContracts state) (eaContract request))
                <*> resolved (resolveReason "reason" (eaReason request))
            )
    committed <-
        commitCommands
            env
            state
            ( WriteContract
                ( EndApportionment
                    contract
                    (eaNumber request)
                    (eaEndedOn request)
                    (Money JPY (eaRefund request))
                    reason
                )
                :| []
            )
    pure . respond committed $ \s ->
        EndApportionmentResponse (displayContractIn (bookContracts s) contract) (eaNumber request)
