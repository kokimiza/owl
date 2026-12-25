-- | コントローラー：部門の登録（FR-MGT-002）。
module Interface.Controller.Management.RegisterDepartment
    ( RegisterDepartmentField (..)
    , registerDepartmentFields
    , registerDepartmentRequest
    , registerDepartmentUseCase
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Command.Management.RegisterDepartment (registerDepartment)
import Application.Port.Management.RegisterDepartment
import Domain.Shared.Validation (toEither)
import Interface.Controller.Form


data RegisterDepartmentField
    = RegisterDepartmentCode
    | RegisterDepartmentName
    | RegisterDepartmentOpenedOn
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 入力欄と初期値（マスタ画面で選んだ部門の今の値）。
registerDepartmentFields :: Day -> [(RegisterDepartmentField, Text)]
registerDepartmentFields today =
    [ (RegisterDepartmentCode, mempty)
    , (RegisterDepartmentName, mempty)
    , (RegisterDepartmentOpenedOn, showDay today)
    ]


registerDepartmentRequest
    :: Form RegisterDepartmentField
    -> Either [FieldError RegisterDepartmentField] RegisterDepartmentRequest
registerDepartmentRequest form =
    toEither
        ( RegisterDepartmentRequest
            <$> text form RegisterDepartmentCode
            <*> text form RegisterDepartmentName
            <*> date form RegisterDepartmentOpenedOn
        )


registerDepartmentUseCase
    :: Form RegisterDepartmentField
    -> Either [FieldError RegisterDepartmentField] (UseCase RegisterDepartmentResponse)
registerDepartmentUseCase form = (\r env s -> registerDepartment env s r) <$> registerDepartmentRequest form
