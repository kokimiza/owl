-- | 日付と明細が同じ仕訳を、別の取引だと確かめる（FR-JNL-013）。二重の記帳なら、片方を取り消す。
module Application.Command.Journal.DistinguishEntries
    ( distinguishEntries
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Journal.DistinguishEntries
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayEntryIn, resolveEntry)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookLedger)
import Domain.Ledger.Journal (JournalCommand (..))


distinguishEntries
    :: CommandEnv
    -> BookState
    -> DistinguishEntriesRequest
    -> Either AppError (Committed DistinguishEntriesResponse)
distinguishEntries env state request = do
    (entries, why) <-
        requested
            ( (,)
                <$> traverse (resolved . resolveEntry (bookLedger state)) (deEntries request)
                <*> resolved (resolveReason "理由" (deReason request))
            )
    committed <- commitCommands env state (WriteJournal (Distinguish entries why) :| [])
    pure
        ( respond
            committed
            (\after -> DistinguishEntriesResponse (map (displayEntryIn (bookLedger after)) entries))
        )
