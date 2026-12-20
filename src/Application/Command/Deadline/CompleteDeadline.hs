{- | 期限の完了記録（FR-DLN-005）。

識別子が実在する期限を指すことを、広い期間の導出と照合して確かめる。
存在しない期限への完了記録は残さない。
-}
module Application.Command.Deadline.CompleteDeadline
    ( completeDeadline
    , deadlineExists
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, addDays, fromGregorian)

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Deadline.CompleteDeadline
import Application.Port.Resolve.Error (RequestError (..), resolved)
import Application.Port.Resolve.Reference (displayDeadlineKey, resolveDeadlineKey)
import Domain.Book (BookCommand (..), BookState)
import Domain.Deadline (Deadline (..), DeadlineCommand (..), DeadlineKey)
import Query.DeadlineView (deadlineView, viewDeadlines)


-- | 導出できる期限か。契約の支払予定は月払いでも100年で1200件程度に収まる。
deadlineExists :: BookState -> DeadlineKey -> Bool
deadlineExists state key =
    key `elem` map deadlineKey (viewDeadlines (deadlineView from end state))
    where
        from = fromGregorian 1900 1 1
        end = addDays (365 * 200) from


completeDeadline
    :: CommandEnv
    -> BookState
    -> CompleteDeadlineRequest
    -> Either AppError (Committed CompleteDeadlineResponse)
completeDeadline env state request = do
    key <- requested (resolved (resolveDeadlineKey state (cdDeadline request)))
    if deadlineExists state key
        then pure ()
        else Left (InvalidRequest [UnknownReference (cdDeadline request)])
    committed <-
        commitCommands
            env
            state
            (WriteDeadline (CompleteDeadline key (cdCompletedOn request) (cdNote request)) :| [])
    pure
        (respond committed (\s -> CompleteDeadlineResponse (displayDeadlineKey s key)))
