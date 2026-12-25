{- | 発生日の来た回を、まとめて下書きにする（FR-MGT-003、MG9）。確定はしない。

金額の決まっていない回は下書きにせず、どの回かを返す。
-}
module Application.Command.Management.DraftDueOccurrences
    ( draftDueOccurrences
    )
where

import Data.Either (partitionEithers)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftDueOccurrences
import Application.Port.Resolve.Reference (displayEntryIn, displayRecurringIn)
import Domain.Book
    ( BookCommand (..)
    , BookError (..)
    , BookState
    , bookJournalTemplates
    , bookLedger
    , bookManagement
    )
import Domain.Management (findRecurring, occurrenceLines, unprocessedOccurrences)
import Domain.Management.Tags (Occurrence (..))


draftDueOccurrences
    :: CommandEnv
    -> BookState
    -> DraftDueOccurrencesRequest
    -> Either AppError (Committed DraftDueOccurrencesResponse)
draftDueOccurrences env state request = do
    commands <-
        maybe
            (Left (if null refused then NothingToRecord else Rejected (map BookManagementError refused)))
            Right
            $ nonEmpty [DraftRecurrence entry occ [] | (entry, occ) <- numbered]
    committed <- commitCommands env state commands
    pure . respond committed $ \s ->
        DraftDueOccurrencesResponse {
            responseDueEntries = map (displayEntryIn (bookLedger s) . fst) numbered
            , responseWithoutAmount =
                [ (displayRecurringIn (bookManagement s) (occurrenceRecurring occ), occurrenceDay occ)
                | (occ, _) <- waiting
                ]
            }
    where
        due =
            unprocessedOccurrences
                (fromMaybe (envToday env) (ddThrough request))
                (bookManagement state)
                (bookLedger state)
        (waiting, ready) =
            partitionEithers
                [ either
                    (Left . (occ,))
                    (const (Right occ))
                    (occurrenceLines (bookJournalTemplates state) recurring day)
                | occ@(Occurrence i day) <- due
                , Just recurring <- [findRecurring i (bookManagement state)]
                ]
        refused = concatMap snd waiting
        numbered = zip (map (`freshId` env) [1 ..]) ready
