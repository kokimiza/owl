-- | プレゼンター：部門の登録（FR-MGT-002）の応答。
module Interface.Presenter.Management.RegisterDepartment
    ( presentRegisterDepartment
    )
where

import Application.Port.Management.RegisterDepartment (RegisterDepartmentResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.RegisterDepartment (registerDepartmentDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterDepartment :: Language -> RegisterDepartmentResponse -> Notice
presentRegisterDepartment lang (RegisterDepartmentResponse x) = Notice Succeeded [registerDepartmentDoneText lang x]
