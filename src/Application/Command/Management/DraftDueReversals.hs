{- | 予定の日の来た期首の取崩しを、まとめて下書きにする（FR-MGT-004、MG11）。確定はしない。

会計期間が転記できない取崩しは下書きにせず、どの仕訳かを返す。
-}
module Application.Command.Management.DraftDueReversals
    ( draftDueReversals
    )
where

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftDueReversals
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookCommand (..), BookError (..), BookState, bookLedger, bookManagement)
import Domain.Book.Context (managementContext)
import Domain.Management (DueDrafts (..), dueReversals)
import Domain.Shared.Occasion (Occasion (..))


draftDueReversals
    :: CommandEnv -> BookState -> Either AppError (Committed DraftDueReversalsResponse)
draftDueReversals env state = do
    commands <-
        someOf
            (map BookManagementError (concatMap snd (notDraftable due)))
            [DraftScheduledReversal entry original today | (entry, (original, _)) <- draftable due]
    committed <- commitCommands env state commands
    pure . respond committed $ \s ->
        DraftDueReversalsResponse {
            responseReversalEntries = map (displayEntryIn (bookLedger s) . fst) (draftable due)
            , responsePeriodNotOpen =
                [(displayEntryIn (bookLedger s) original, day) | ((original, day), _) <- notDraftable due]
            }
    where
        today = envToday env
        due =
            dueReversals
                (managementContext Recording state)
                (map (`freshId` env) [1 ..])
                today
                (bookManagement state)
