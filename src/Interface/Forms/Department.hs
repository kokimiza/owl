-- | 部門の入力欄の画面（FR-MGT-002）。
module Interface.Forms.Department
    ( registerDepartmentForm
    , closeDepartmentForm
    , placeDepartmentForm
    )
where

import Interface.Catalog.Management.CloseDepartment
    ( closeDepartmentFieldLabel
    , closeDepartmentTitle
    )
import Interface.Catalog.Management.PlaceDepartment
    ( placeDepartmentFieldLabel
    , placeDepartmentTitle
    )
import Interface.Catalog.Management.RegisterDepartment
    ( registerDepartmentFieldLabel
    , registerDepartmentTitle
    )
import Interface.Controller.Management.CloseDepartment
    ( CloseDepartmentField
    , closeDepartmentUseCase
    )
import Interface.Controller.Management.PlaceDepartment
    ( PlaceDepartmentField
    , placeDepartmentUseCase
    )
import Interface.Controller.Management.RegisterDepartment
    ( RegisterDepartmentField
    , registerDepartmentUseCase
    )
import Interface.Forms.Definition
import Interface.Presenter.Management.CloseDepartment (presentCloseDepartment)
import Interface.Presenter.Management.PlaceDepartment (presentPlaceDepartment)
import Interface.Presenter.Management.RegisterDepartment (presentRegisterDepartment)


registerDepartmentForm :: FormDefinition RegisterDepartmentField
registerDepartmentForm =
    masterDefinition
        registerDepartmentTitle
        registerDepartmentFieldLabel
        presentRegisterDepartment
        registerDepartmentUseCase


closeDepartmentForm :: FormDefinition CloseDepartmentField
closeDepartmentForm =
    masterDefinition
        closeDepartmentTitle
        closeDepartmentFieldLabel
        presentCloseDepartment
        closeDepartmentUseCase


placeDepartmentForm :: FormDefinition PlaceDepartmentField
placeDepartmentForm =
    masterDefinition
        placeDepartmentTitle
        placeDepartmentFieldLabel
        presentPlaceDepartment
        placeDepartmentUseCase
