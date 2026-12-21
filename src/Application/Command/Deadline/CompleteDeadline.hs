{- | 期限の完了記録（FR-DLN-005）。

帳簿から導出できない期限への完了記録は、ドメインが拒否する（'Domain.Deadline.UnknownDeadline'）。
-}
module Application.Command.Deadline.CompleteDeadline (completeDeadline) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Deadline.CompleteDeadline
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDeadlineKey, resolveDeadlineKey)
import Domain.Book (BookCommand (..), BookState)
import Domain.Deadline (DeadlineCommand (..))


completeDeadline
    :: CommandEnv
    -> BookState
    -> CompleteDeadlineRequest
    -> Either AppError (Committed CompleteDeadlineResponse)
completeDeadline env state request = do
    key <- requested (resolved (resolveDeadlineKey state (cdDeadline request)))
    committed <-
        commitCommands
            env
            state
            (WriteDeadline (CompleteDeadline key (cdCompletedOn request) (cdNote request)) :| [])
    pure
        (respond committed (\s -> CompleteDeadlineResponse (displayDeadlineKey s key)))
