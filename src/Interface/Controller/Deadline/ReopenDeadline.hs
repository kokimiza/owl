-- | コントローラー：期限の完了記録の取消（FR-DLN-005）。入力欄を 'ReopenDeadlineRequest' に詰め替える。
module Interface.Controller.Deadline.ReopenDeadline
    ( ReopenDeadlineField (..)
    , reopenDeadlineFields
    , reopenDeadlineUseCase
    )
where

import Data.Text (Text)

import Application.Command.Deadline.ReopenDeadline (reopenDeadline)
import Application.Port.Deadline.ReopenDeadline
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data ReopenDeadlineField
    = ReopenDeadlineDeadline
    | ReopenDeadlineReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


reopenDeadlineFields :: Text -> [(ReopenDeadlineField, Text)]
reopenDeadlineFields ref =
    [ (ReopenDeadlineDeadline, ref)
    , (ReopenDeadlineReason, mempty)
    ]


reopenDeadlineUseCase
    :: Form ReopenDeadlineField -> Either [FieldError ReopenDeadlineField] (UseCase ReopenDeadlineResponse)
reopenDeadlineUseCase form =
    (\r env s -> reopenDeadline env s r)
        <$> toEither
            (ReopenDeadlineRequest <$> text form ReopenDeadlineDeadline <*> text form ReopenDeadlineReason)
