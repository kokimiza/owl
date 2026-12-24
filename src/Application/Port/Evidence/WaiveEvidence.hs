-- | 証憑不要・取得不能の宣言（FR-EVD-007, FR-TRC-025）：リクエストとレスポンス（Port）。
module Application.Port.Evidence.WaiveEvidence
    ( WaiveEvidenceRequest (..)
    , WaiverInput (..)
    , WaiveEvidenceResponse (..)
    )
where

import Data.Text (Text)

import Domain.Evidence (WaiverKind)


data WaiveEvidenceRequest = WaiveEvidenceRequest {
    weSubject :: Text
    , weKind :: WaiverInput
    , weReason :: Text
    }
    deriving stock (Eq, Show)


-- | 証憑が存在しない理由の指定。法令上の例外は、帳簿が採用した規則を @\<規則\>\@\<版\>@ で指す。
data WaiverInput
    = Plain WaiverKind
    | ByLegalException Text
    deriving stock (Eq, Show)


newtype WaiveEvidenceResponse = WaiveEvidenceResponse {responseWaiver :: Text}
    deriving stock (Eq, Show)
