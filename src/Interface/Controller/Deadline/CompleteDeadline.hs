-- | コントローラー：期限の完了記録（FR-DLN-005）。入力欄を 'CompleteDeadlineRequest' に詰め替える。
module Interface.Controller.Deadline.CompleteDeadline
    ( CompleteDeadlineField (..)
    , completeDeadlineFields
    , completeDeadlineUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Deadline.CompleteDeadline (completeDeadline)
import Application.Port.Deadline.CompleteDeadline
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data CompleteDeadlineField
    = CompleteDeadlineDeadline
    | CompleteDeadlineCompletedOn
    | CompleteDeadlineNote
    deriving stock (Bounded, Enum, Eq, Ord, Show)


completeDeadlineFields :: Text -> Day -> [(CompleteDeadlineField, Text)]
completeDeadlineFields ref today =
    [ (CompleteDeadlineDeadline, ref)
    , (CompleteDeadlineCompletedOn, showDay today)
    , (CompleteDeadlineNote, mempty)
    ]


completeDeadlineUseCase
    :: Form CompleteDeadlineField
    -> Either [FieldError CompleteDeadlineField] (UseCase CompleteDeadlineResponse)
completeDeadlineUseCase form =
    (\r env s -> completeDeadline env s r)
        <$> toEither
            ( CompleteDeadlineRequest
                <$> text form CompleteDeadlineDeadline
                <*> date form CompleteDeadlineCompletedOn
                <*> optional form CompleteDeadlineNote
            )
