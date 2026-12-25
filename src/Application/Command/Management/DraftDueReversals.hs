{- | 予定の日の来た期首の取崩しを、まとめて下書きにする（FR-MGT-004、MG11）。確定はしない。

会計期間が転記できない取崩しは下書きにせず、どの仕訳かを返す。
-}
module Application.Command.Management.DraftDueReversals
    ( draftDueReversals
    )
where

import Data.Either (partitionEithers)
import Data.List.NonEmpty (nonEmpty)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DraftDueReversals
import Application.Port.Resolve.Reference (displayEntryIn)
import Domain.Book (BookCommand (..), BookError (..), BookState, bookLedger, bookManagement)
import Domain.Book.Context (managementContext)
import Domain.Management (draftScheduledReversal, unprocessedReversals)


draftDueReversals
    :: CommandEnv -> BookState -> Either AppError (Committed DraftDueReversalsResponse)
draftDueReversals env state = do
    commands <-
        maybe
            (Left (if null refused then NothingToRecord else Rejected (map BookManagementError refused)))
            Right
            $ nonEmpty [DraftScheduledReversal entry original today | (entry, original) <- ready]
    committed <- commitCommands env state commands
    pure . respond committed $ \s ->
        DraftDueReversalsResponse {
            responseReversalEntries = map (displayEntryIn (bookLedger s) . fst) ready
            , responsePeriodNotOpen =
                [(displayEntryIn (bookLedger s) original, day) | (original, day, _) <- waiting]
            }
    where
        today = envToday env
        due = unprocessedReversals today (bookManagement state) (bookLedger state)
        (waiting, ready) =
            partitionEithers
                [ either (Left . (original,day,)) (const (Right (entry, original))) drafted
                | (entry, (original, day)) <- zip (map (`freshId` env) [1 ..]) due
                , let
                    drafted =
                        draftScheduledReversal (managementContext state) entry original today (bookManagement state)
                ]
        refused = concat [errors | (_, _, errors) <- waiting]
