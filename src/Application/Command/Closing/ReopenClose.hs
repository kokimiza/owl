-- | 締めの再開（FR-CLS-018）。最も新しい締めだけを再開でき、締めと確定した報告は再開の理由とともに残る。
module Application.Command.Closing.ReopenClose
    ( reopenClose
    )
where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Closing.ReopenClose
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayCloseIn, resolveClose)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookClosings, emptyCheckInputs)
import Domain.Book.Reopening (confirmReopening)
import Domain.Closing (ClosingCommand (..))


reopenClose
    :: CommandEnv -> BookState -> ReopenCloseRequest -> Either AppError (Committed ReopenCloseResponse)
reopenClose env state request = do
    (close, reason) <-
        requested
            ( (,)
                <$> resolved (resolveClose (bookClosings state) (roClose request))
                <*> resolved (resolveReason "reason" (roReason request))
            )
    -- 再開は検証を伴わないので、検証の入力は空でよい
    committed <-
        commitCommands env state (WriteClosing emptyCheckInputs (ReopenClose close reason) :| [])
    -- 再開できると分かってから、申告済みの期間かを確かめる
    first Rejected (confirmReopening (roKnowsFiled request) close state)
    pure (respond committed (ReopenCloseResponse . flip displayCloseIn close . bookClosings))
