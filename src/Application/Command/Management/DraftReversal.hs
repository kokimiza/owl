-- | 期首の取崩しの下書き（FR-MGT-004、MG11・MG12）。確定はしない。
module Application.Command.Management.DraftReversal
    ( draftReversal
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftReversal
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Domain.Book (BookCommand (..), BookState, bookLedger)


draftReversal
    :: CommandEnv -> BookState -> DraftReversalRequest -> Either AppError (Committed DraftReversalResponse)
draftReversal env state request = do
    original <- requested (resolved (resolveEntry (bookLedger state) (drvEntry request)))
    let
        entry = freshId 1 env
    committed <- commitCommands env state (DraftScheduledReversal entry original (envToday env) :| [])
    pure (respond committed (\s -> DraftReversalResponse (displayEntryIn (bookLedger s) entry)))
