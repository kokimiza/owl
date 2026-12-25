-- | 誤って記録した相手方の予定表の取消（FR-SCH-003）。記録は理由とともに残り、予定は計算か前の予定表に戻る。
module Application.Command.Contract.WithdrawCounterpartySchedule
    ( withdrawCounterpartySchedule
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Contract.WithdrawCounterpartySchedule
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayContractIn, resolveContract)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookContracts)
import Domain.Contract (ContractCommand (..))


withdrawCounterpartySchedule
    :: CommandEnv
    -> BookState
    -> WithdrawCounterpartyScheduleRequest
    -> Either AppError (Committed WithdrawCounterpartyScheduleResponse)
withdrawCounterpartySchedule env state request = do
    (contract, reason) <-
        requested
            ( (,)
                <$> resolved (resolveContract (bookContracts state) (wsContract request))
                <*> resolved (resolveReason "reason" (wsReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteContract (WithdrawCounterpartySchedule contract (wsNumber request) reason) :| [])
    pure
        ( respond
            committed
            (\s -> WithdrawCounterpartyScheduleResponse (displayContractIn (bookContracts s) contract))
        )
