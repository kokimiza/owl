-- | プレゼンター：契約書の証憑の紐付け解除（FR-CTR-004）の応答。
module Interface.Presenter.Contract.UnlinkContractEvidence
    ( presentUnlinkContractEvidence
    )
where

import Application.Port.Contract.UnlinkContractEvidence (UnlinkContractEvidenceResponse (..))
import Interface.Catalog.Contract.UnlinkContractEvidence (unlinkContractEvidenceDoneText)
import Interface.Catalog.Language (Language)
import Interface.Presenter.Notice (Notice (..), Tone (..))


presentUnlinkContractEvidence :: Language -> UnlinkContractEvidenceResponse -> Notice
presentUnlinkContractEvidence lang response = Notice Succeeded [unlinkContractEvidenceDoneText lang (responseUnlinkedContract response)]
