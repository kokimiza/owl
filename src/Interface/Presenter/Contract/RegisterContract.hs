-- | プレゼンター：契約の登録（FR-CTR-001）の応答。
module Interface.Presenter.Contract.RegisterContract
    ( presentRegisterContract
    )
where

import Application.Port.Contract.RegisterContract (RegisterContractResponse (..))
import Interface.Catalog.Contract.RegisterContract (registerContractDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentRegisterContract :: Language -> RegisterContractResponse -> Notice
presentRegisterContract lang response = Notice Succeeded [registerContractDoneText lang (responseContract response)]
