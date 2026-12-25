-- | コントローラー：部門の閉鎖（FR-MGT-002）。
module Interface.Controller.Management.CloseDepartment
    ( CloseDepartmentField (..)
    , closeDepartmentFields
    , closeDepartmentRequest
    , closeDepartmentUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Management.CloseDepartment (closeDepartment)
import Application.Port.Management.CloseDepartment
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data CloseDepartmentField
    = CloseDepartmentDepartment
    | CloseDepartmentLastDay
    | CloseDepartmentReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ部門の今の値）。
closeDepartmentFields :: Text -> Day -> [(CloseDepartmentField, Text)]
closeDepartmentFields department today =
    [ (CloseDepartmentDepartment, department)
    , (CloseDepartmentLastDay, showDay today)
    , (CloseDepartmentReason, mempty)
    ]


closeDepartmentRequest
    :: Form CloseDepartmentField -> Either [FieldError CloseDepartmentField] CloseDepartmentRequest
closeDepartmentRequest form =
    toEither
        ( CloseDepartmentRequest
            <$> text form CloseDepartmentDepartment
            <*> date form CloseDepartmentLastDay
            <*> text form CloseDepartmentReason
        )


closeDepartmentUseCase
    :: Form CloseDepartmentField
    -> Either [FieldError CloseDepartmentField] (UseCase CloseDepartmentResponse)
closeDepartmentUseCase form = (\r env s -> closeDepartment env s r) <$> closeDepartmentRequest form
