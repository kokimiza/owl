-- | 契約書の証憑の紐付けの解除（FR-CTR-004）：リクエストとレスポンス（Port）。
module Application.Port.Contract.UnlinkContractEvidence
    ( UnlinkContractEvidenceRequest (..)
    , UnlinkContractEvidenceResponse (..)
    )
where

import Data.Text (Text)


data UnlinkContractEvidenceRequest = UnlinkContractEvidenceRequest {
    uceContract :: Text
    , uceEvidence :: Text
    , uceReason :: Text
    }
    deriving stock (Eq, Show)


newtype UnlinkContractEvidenceResponse = UnlinkContractEvidenceResponse {responseUnlinkedContract :: Text}
    deriving stock (Eq, Show)
