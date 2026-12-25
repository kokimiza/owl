-- | 定期取引の一つの回の下書き（FR-MGT-003、MG9）。確定はしない。
module Application.Command.Management.DraftOccurrence
    ( draftOccurrence
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftOccurrence
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveRecurring)
import Application.Port.Resolve.Value (resolveAmount)
import Domain.Book (BookCommand (..), BookState, bookLedger, bookManagement)
import Domain.Management.Tags (Occurrence (..))


draftOccurrence
    :: CommandEnv
    -> BookState
    -> DraftOccurrenceRequest
    -> Either AppError (Committed DraftOccurrenceResponse)
draftOccurrence env state request = do
    (recurring, amounts) <-
        requested
            ( (,)
                <$> resolved (resolveRecurring (bookManagement state) (doRecurring request))
                <*> traverse (\(n, amount) -> (n,) <$> resolved (resolveAmount amount)) (doAmounts request)
            )
    let
        entry = freshId 1 env
    committed <-
        commitCommands env state (DraftRecurrence entry (Occurrence recurring (doOn request)) amounts :| [])
    pure (respond committed (\s -> DraftOccurrenceResponse (displayEntryIn (bookLedger s) entry)))
