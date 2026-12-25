-- | プレゼンター：部門の閉鎖（FR-MGT-002）の応答。
module Interface.Presenter.Management.CloseDepartment
    ( presentCloseDepartment
    )
where

import Application.Port.Management.CloseDepartment (CloseDepartmentResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.CloseDepartment (closeDepartmentDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentCloseDepartment :: Language -> CloseDepartmentResponse -> Notice
presentCloseDepartment lang (CloseDepartmentResponse x) = Notice Succeeded [closeDepartmentDoneText lang x]
