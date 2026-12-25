-- | 予定の回と仕訳の対応付け（FR-SCH-006、PS6）。予定も仕訳も変えず、対応だけを記録する。
module Application.Command.Contract.MatchPayment
    ( matchPayment
    )
where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.MatchPayment
import Application.Port.Contract.SettlementInput (resolveBasis)
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract, resolveEntry)
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Book (BookCommand (..), BookState, bookContracts, bookLedger)
import Domain.Contract (ContractCommand (..))
import Domain.Contract.Settlement (SettlementPart (..))


matchPayment
    :: CommandEnv -> BookState -> MatchPaymentRequest -> Either AppError (Committed MatchPaymentResponse)
matchPayment env state request = do
    (contract, entry, parts, basis) <-
        requested
            ( (,,,)
                <$> resolved (resolveContract (bookContracts state) (mpContract request))
                <*> resolved (resolveEntry (bookLedger state) (mpEntry request))
                <*> traverse partOf (mpParts request)
                <*> resolved (resolveBasis (mpBasis request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (AssignSettlement contract (mpPayment request) entry (nonEmpty parts) basis) :| [])
    pure (respond committed (\s -> MatchPaymentResponse (displayContractIn (bookContracts s) contract)))
    where
        partOf (purpose, line, amount) = SettlementPart purpose line <$> resolved (resolveAmount amount)
