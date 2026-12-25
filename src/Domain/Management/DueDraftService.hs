{- | 期日が来た予定を、下書きにできるものとできないものに分ける（設計書 6.24.3・6.24.4、FR-MGT-004）。

一つの予定が作れないだけで残りを止めないため、一件ずつ下書きの規則（MG9・MG11）で確かめる。
-}
module Domain.Management.DueDraftService
    ( DueDrafts (..)
    , dueOccurrences
    , dueReversals
    )
where

import Data.Either (partitionEithers)
import Data.Time.Calendar (Day)

import Domain.Ledger.JournalEntry (EntryId)
import Domain.Management.Context (ManagementContext (..))
import Domain.Management.Error (ManagementError)
import Domain.Management.RecurrenceService (draftRecurrence, unprocessedOccurrences)
import Domain.Management.ReversalService (draftScheduledReversal, unprocessedReversals)
import Domain.Management.State (ManagementState)
import Domain.Management.Tags (Occurrence)


-- | 'draftable' は新しい仕訳の識別子と、下書きにできる予定。
data DueDrafts due = DueDrafts {
    draftable :: [(EntryId, due)]
    , notDraftable :: [(due, [ManagementError])]
    }
    deriving stock (Eq, Show)


-- | その日までに発生日が来た、まだ下書きのない定期取引の発生回。金額を渡さないと作れない回は、作れないものに入る。
dueOccurrences :: ManagementContext -> [EntryId] -> Day -> ManagementState -> DueDrafts Occurrence
dueOccurrences ctx newEntries through state =
    judged
        (\entry occurrence -> draftRecurrence ctx entry occurrence [] state)
        newEntries
        (unprocessedOccurrences through state (managementLedger ctx))


-- | 予定の日が来た、まだ下書きのない期首の取崩し（元の仕訳と予定の日）。
dueReversals :: ManagementContext -> [EntryId] -> Day -> ManagementState -> DueDrafts (EntryId, Day)
dueReversals ctx newEntries today state =
    judged
        (\entry (original, _) -> draftScheduledReversal ctx entry original today state)
        newEntries
        (unprocessedReversals today state (managementLedger ctx))


judged
    :: (EntryId -> due -> Either [ManagementError] drafted) -> [EntryId] -> [due] -> DueDrafts due
judged draft newEntries dues = DueDrafts ready refused
    where
        (refused, ready) =
            partitionEithers
                [ either (Left . (due,)) (const (Right (entry, due))) (draft entry due)
                | (entry, due) <- zip newEntries dues
                ]
