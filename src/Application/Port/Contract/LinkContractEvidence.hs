-- | 契約書の証憑の紐付け（FR-CTR-004）：リクエストとレスポンス（Port）。
module Application.Port.Contract.LinkContractEvidence
    ( LinkContractEvidenceRequest (..)
    , LinkContractEvidenceResponse (..)
    )
where

import Data.Text (Text)


data LinkContractEvidenceRequest = LinkContractEvidenceRequest {
    lceContract :: Text
    , lceEvidence :: Text
    , lceReason :: Text
    }
    deriving stock (Eq, Show)


newtype LinkContractEvidenceResponse = LinkContractEvidenceResponse {responseLinkedContract :: Text}
    deriving stock (Eq, Show)
