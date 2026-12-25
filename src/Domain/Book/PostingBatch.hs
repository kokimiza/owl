{- | 確定できる下書きの一括の選別（FR-JNL-008）。

会計日の順に、前の下書きを確定した後の帳簿で次を確かめる。確定できないものは、理由とともに下書きのまま残す。
-}
module Domain.Book.PostingBatch
    ( PostingBatch (..)
    , postableDrafts
    )
where

import Data.List (sortOn)
import Data.Text (Text)

import Domain.Book (applyEvent, decide)
import Domain.Book.Command (BookCommand (..), BookError)
import Domain.Book.State (BookState, bookLedger, bookYears)
import Domain.Ledger.JournalEntry (EntryId, accountingDate, entryId, findDraftEntries)
import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), findPeriod)

import Domain.Ledger.Journal qualified as Journal


data PostingBatch = PostingBatch {
    postingCommands :: [BookCommand]
    , postedDrafts :: [EntryId]
    , remainingDrafts :: [(EntryId, [BookError])]
    }
    deriving stock (Eq, Show)


-- | 会計期間を指定すれば、会計日がその期間の下書きだけを対象にする。
postableDrafts :: Maybe Text -> BookState -> PostingBatch
postableDrafts period state =
    PostingBatch (map post postable) postable (reverse remaining)
    where
        postable = reverse done
        (_, done, remaining) = foldl' step (state, [], []) drafts
        drafts =
            [ entryId entry
            | entry <- sortOn (\e -> (accountingDate e, entryId e)) (findDraftEntries (bookLedger state))
            , all (isWithin (accountingDate entry)) period
            ]
        isWithin day wanted = case findPeriod mempty day (bookYears state) of
            InPeriod (PeriodId p) _ -> p == wanted
            NoFiscalYear -> False
        post entry = WriteJournal (Journal.Post entry [])
        step (provisional, posted, left) entry = case decide (post entry) provisional of
            Right events -> (foldl' applyEvent provisional events, entry : posted, left)
            Left problems -> (provisional, posted, (entry, problems) : left)
