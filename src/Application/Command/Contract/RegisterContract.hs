-- | 契約の登録（FR-CTR-001）。
module Application.Command.Contract.RegisterContract
    ( registerContract
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.Input (resolveContractContent)
import Application.Port.Contract.RegisterContract
import Application.Port.Resolve.Reference (displayContractIn)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


registerContract
    :: CommandEnv
    -> BookState
    -> RegisterContractRequest
    -> Either AppError (Committed RegisterContractResponse)
registerContract env state request = do
    content <- requested (resolveContractContent state (rcContractContent request))
    let
        contract = freshId 1 env
    committed <-
        commitCommands
            env
            state
            (WriteContract (RegisterContract contract content) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterContractResponse (displayContractIn (bookContracts s) contract))
        )
