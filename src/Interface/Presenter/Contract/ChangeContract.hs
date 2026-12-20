-- | プレゼンター：契約の変更（FR-CTR-002）の応答。
module Interface.Presenter.Contract.ChangeContract
    ( presentChangeContract
    )
where

import Application.Port.Contract.ChangeContract (ChangeContractResponse (..))
import Interface.Catalog.Contract.ChangeContract (changeContractDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentChangeContract :: Language -> ChangeContractResponse -> Notice
presentChangeContract lang response = Notice Succeeded [changeContractDoneText lang (responseChangedContract response)]
