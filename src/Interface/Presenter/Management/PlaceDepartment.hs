-- | プレゼンター：部門の位置の変更：一つの部門の上の部門を変えた階層の版を採用する（FR-MGT-002、MG6）の応答。
module Interface.Presenter.Management.PlaceDepartment
    ( presentPlaceDepartment
    )
where

import Application.Port.Management.AdoptHierarchy (AdoptHierarchyResponse (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.PlaceDepartment (placeDepartmentDoneText)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentPlaceDepartment :: Language -> AdoptHierarchyResponse -> Notice
presentPlaceDepartment lang (AdoptHierarchyResponse x) = Notice Succeeded [placeDepartmentDoneText lang x]
