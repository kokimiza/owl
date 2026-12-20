-- | プレゼンター：契約の解約（FR-CTR-002）の応答。
module Interface.Presenter.Contract.TerminateContract
    ( presentTerminateContract
    )
where

import Application.Port.Contract.TerminateContract (TerminateContractResponse (..))
import Interface.Catalog.Contract.TerminateContract (terminateContractDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentTerminateContract :: Language -> TerminateContractResponse -> Notice
presentTerminateContract lang response = Notice Succeeded [terminateContractDoneText lang (responseTerminatedContract response)]
