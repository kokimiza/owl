-- | プレゼンター：契約書の証憑の紐付け（FR-CTR-004）の応答。
module Interface.Presenter.Contract.LinkContractEvidence
    ( presentLinkContractEvidence
    )
where

import Application.Port.Contract.LinkContractEvidence (LinkContractEvidenceResponse (..))
import Interface.Catalog.Contract.LinkContractEvidence (linkContractEvidenceDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentLinkContractEvidence :: Language -> LinkContractEvidenceResponse -> Notice
presentLinkContractEvidence lang response = Notice Succeeded [linkContractEvidenceDoneText lang (responseLinkedContract response)]
