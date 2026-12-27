-- | 管理会計の画面に並べる、定期取引の回と期首の取崩しの予定
module Query.ManagementView.Upcoming
    ( managementOccurrences
    , managementReversals
    )
where

import Data.Time.Calendar (Day)

import Domain.Book (BookState, bookEvidence, bookLedger, bookManagement)
import Domain.Book.Context (managementContext)
import Domain.Shared.Occasion (Occasion (..))
import Query.RecurringView (RecurringOccurrenceView, attentionOccurrences, recurringView)
import Query.ReversalView (ReversalPlanView, attentionReversals, reversalView)


-- | 定期取引のタブに並べる回。
managementOccurrences :: Day -> BookState -> [RecurringOccurrenceView]
managementOccurrences today state =
    attentionOccurrences
        (recurringView today (managementContext Recording state) (bookManagement state) (bookEvidence state))


-- | 期首の取崩しのタブに並べる予定。
managementReversals :: Day -> BookState -> [ReversalPlanView]
managementReversals today state =
    attentionReversals (reversalView today (bookManagement state) (bookLedger state))
