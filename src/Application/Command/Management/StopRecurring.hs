-- | 定期取引の停止（FR-MGT-003、MG10）。止める日より前の回は、止めた後も処理できる。
module Application.Command.Management.StopRecurring
    ( stopRecurring
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.StopRecurring
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayRecurringIn, resolveRecurring)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (StopRecurring))


stopRecurring
    :: CommandEnv -> BookState -> StopRecurringRequest -> Either AppError (Committed StopRecurringResponse)
stopRecurring env state request = do
    (recurring, reason) <-
        requested
            ( (,)
                <$> resolved (resolveRecurring (bookManagement state) (srRecurring request))
                <*> resolved (resolveReason "reason" (srReason request))
            )
    committed <-
        commitCommands env state (WriteManagement (StopRecurring recurring (srFrom request) reason) :| [])
    pure
        (respond committed (\s -> StopRecurringResponse (displayRecurringIn (bookManagement s) recurring)))
