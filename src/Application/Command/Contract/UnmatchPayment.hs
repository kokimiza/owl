-- | 予定の回と仕訳の対応付けの取消（FR-SCH-006）。仕訳は取り消さない。
module Application.Command.Contract.UnmatchPayment
    ( unmatchPayment
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.UnmatchPayment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract, resolveEntry)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts, bookLedger)
import Domain.Contract (ContractCommand (..))


unmatchPayment
    :: CommandEnv
    -> BookState
    -> UnmatchPaymentRequest
    -> Either AppError (Committed UnmatchPaymentResponse)
unmatchPayment env state request = do
    (contract, entry, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveContract (bookContracts state) (upContract request))
                <*> resolved (resolveEntry (bookLedger state) (upEntry request))
                <*> resolved (resolveReason "reason" (upReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (WithdrawSettlement contract (upPayment request) entry reason) :| [])
    pure
        (respond committed (\s -> UnmatchPaymentResponse (displayContractIn (bookContracts s) contract)))
