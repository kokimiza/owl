-- | 未処理の一覧：下書き・証憑の不足・期日の過ぎた明細・確認待ちの証憑
module Query.FinancialView.Pending
    ( PendingKind (..)
    , PendingRow (..)
    , pendingItems
    )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book (BookState, bookEvidence, bookLedger)
import Domain.Book.EntryEvidence (lacksEvidence)
import Domain.Evidence (awaitsConfirmation, findAllEvidence)
import Domain.Ledger.Journal
    ( EntryId
    , accountingDate
    , debitTotal
    , description
    , entryId
    , findDraftEntries
    )
import Query.FinancialView.Clearing
import Query.FinancialView.Common


-- 未処理・証憑確認・消込 ----------------------------------------------------

data PendingKind
    = PendingDraft
    | PendingEvidence
    | PendingOverdue
    | PendingUnconfirmedEvidence
    | PendingApproval
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data PendingRow = PendingRow {
    pendingKind :: PendingKind
    , pendingDate :: Maybe Day
    , pendingTitle :: Text
    , pendingDetail :: Text
    , pendingAmount :: Integer
    , pendingEntry :: Maybe EntryId
    }
    deriving stock (Eq, Show)


pendingItems :: Day -> BookState -> [PendingRow]
pendingItems today state = drafts <> missingEvidence <> overdue <> unconfirmed
    where
        lacks = lacksEvidence state
        drafts =
            [ PendingRow
                PendingDraft
                (Just (accountingDate entry))
                (description entry)
                mempty
                (debitTotal entry)
                (Just (entryId entry))
            | entry <- findDraftEntries (bookLedger state)
            ]
        missingEvidence =
            [ PendingRow
                PendingEvidence
                (Just (accountingDate entry))
                (description entry)
                mempty
                (debitTotal entry)
                (Just (entryId entry))
            | entry <- postedEntries state
            , lacks entry
            ]
        overdue =
            [ PendingRow
                PendingOverdue
                (clearingDueDate r)
                (clearingDescription r)
                (fromMaybe mempty (clearingCounterparty r))
                (clearingRemaining r)
                (Just (clearingEntry r))
            | r <- clearingRows today state
            , clearingOverdue r
            ]
        unconfirmed =
            [ PendingRow PendingUnconfirmedEvidence Nothing mempty mempty 0 Nothing
            | evidence <- findAllEvidence (bookEvidence state)
            , awaitsConfirmation evidence
            ]
