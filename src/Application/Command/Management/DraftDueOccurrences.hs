{- | 発生日の来た回を、まとめて下書きにする（FR-MGT-003、MG9）。確定はしない。

金額の決まっていない回は下書きにせず、どの回かを返す。
-}
module Application.Command.Management.DraftDueOccurrences
    ( draftDueOccurrences
    )
where

import Data.Maybe (fromMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftDueOccurrences
import Application.Port.Resolve.Reference (displayEntryIn, displayRecurringIn)
import Domain.Book (BookCommand (..), BookError (..), BookState, bookLedger, bookManagement)
import Domain.Book.Context (managementContext)
import Domain.Management (DueDrafts (..), dueOccurrences)
import Domain.Management.Tags (Occurrence (..))
import Domain.Shared.Occasion (Occasion (..))


draftDueOccurrences
    :: CommandEnv
    -> BookState
    -> DraftDueOccurrencesRequest
    -> Either AppError (Committed DraftDueOccurrencesResponse)
draftDueOccurrences env state request = do
    commands <-
        someOf
            (map BookManagementError (concatMap snd (notDraftable due)))
            [DraftRecurrence entry occurrence [] | (entry, occurrence) <- draftable due]
    committed <- commitCommands env state commands
    pure . respond committed $ \s ->
        DraftDueOccurrencesResponse {
            responseDueEntries = map (displayEntryIn (bookLedger s) . fst) (draftable due)
            , responseWithoutAmount =
                [ (displayRecurringIn (bookManagement s) (occurrenceRecurring occurrence), occurrenceDay occurrence)
                | (occurrence, _) <- notDraftable due
                ]
            }
    where
        due =
            dueOccurrences
                (managementContext Recording state)
                (map (`freshId` env) [1 ..])
                (fromMaybe (envToday env) (ddThrough request))
                (bookManagement state)
