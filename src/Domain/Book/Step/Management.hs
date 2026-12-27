-- | 届いた管理会計の記録の、やり直し（eyrie の設計書 8.4「定期取引・期首の取崩し・予算・配賦」）。
module Domain.Book.Step.Management
    ( redecideManagement
    , redecideRecurrence
    , redecideScheduledReversal
    )
where

import Data.Bifunctor (bimap)

import Domain.Book (BookError (..))
import Domain.Book.Context
import Domain.Book.State
import Domain.Book.Step.Cell
import Domain.Event
import Domain.Ledger.Journal (EntryId, JournalEntry)
import Domain.Management
import Domain.Management.Tags (Occurrence)
import Domain.Shared.Occasion (Occasion (..))


-- | @knew@ は、その範囲の今の値を、書いた人が知っていたか。仕訳辞書の明細と突き合わせられるかを決める。
redecideManagement
    :: (Cell -> Bool) -> ManagementEvent -> BookState -> Either [BookError] [DomainEvent]
redecideManagement knew event state =
    bimap
        (map BookManagementError)
        (map ManagementEvent)
        (decide (receivingContext knew state) (commandOf event) (bookManagement state))


-- | 定期取引の回から作った下書き。
redecideRecurrence
    :: (Cell -> Bool) -> JournalEntry -> Occurrence -> BookState -> Either [BookError] [DomainEvent]
redecideRecurrence knew entry occurrence state =
    bimap
        (map BookManagementError)
        (pure . JournalEvent)
        (receiveRecurrence (receivingContext knew state) entry occurrence (bookManagement state))


-- | 期首の取崩しの予定から作った下書き。
redecideScheduledReversal
    :: (Cell -> Bool) -> JournalEntry -> EntryId -> BookState -> Either [BookError] [DomainEvent]
redecideScheduledReversal knew entry original state =
    bimap
        (map BookManagementError)
        (pure . JournalEvent)
        (receiveScheduledReversal (receivingContext knew state) entry original (bookManagement state))


receivingContext :: (Cell -> Bool) -> BookState -> ManagementContext
receivingContext knew state =
    (managementContext Receiving state) {hasSeenTemplate = knew . JournalTemplateCell}
