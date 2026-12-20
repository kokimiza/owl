-- | 期限の完了記録の取消（FR-DLN-005）。経緯はイベントに残る。
module Application.Command.Deadline.ReopenDeadline
    ( reopenDeadline
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Deadline.ReopenDeadline
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDeadlineKey, resolveDeadlineKey)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState)
import Domain.Deadline (DeadlineCommand (..))


reopenDeadline
    :: CommandEnv
    -> BookState
    -> ReopenDeadlineRequest
    -> Either AppError (Committed ReopenDeadlineResponse)
reopenDeadline env state request = do
    (key, reason) <-
        requested
            ( (,)
                <$> resolved (resolveDeadlineKey state (rdDeadline request))
                <*> resolved (resolveReason "reason" (rdReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteDeadline (ReopenDeadline key reason) :| [])
    pure
        (respond committed (\s -> ReopenDeadlineResponse (displayDeadlineKey s key)))
