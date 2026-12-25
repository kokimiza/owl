-- | 定期取引の金額の変更（FR-MGT-003、MG10）。適用開始日より前の回と、作った仕訳は変えない。
module Application.Command.Management.ChangeRecurringAmount
    ( changeRecurringAmount
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.ChangeRecurringAmount
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayRecurringIn, resolveRecurring)
import Application.Port.Resolve.Value (resolveAmount, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (ChangeRecurringAmount))


changeRecurringAmount
    :: CommandEnv
    -> BookState
    -> ChangeRecurringAmountRequest
    -> Either AppError (Committed ChangeRecurringAmountResponse)
changeRecurringAmount env state request = do
    (recurring, amounts, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveRecurring (bookManagement state) (craRecurring request))
                <*> traverse (\(n, amount) -> (n,) <$> resolved (resolveAmount amount)) (craAmounts request)
                <*> resolved (resolveReason "reason" (craReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteManagement (ChangeRecurringAmount recurring (craFrom request) amounts reason) :| [])
    pure
        ( respond
            committed
            (\s -> ChangeRecurringAmountResponse (displayRecurringIn (bookManagement s) recurring))
        )
