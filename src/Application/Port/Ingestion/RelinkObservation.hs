-- | 観測情報の対応付けの訂正（FR-COR-*、設計書 11.2 の @owl amend OBS@）：リクエストとレスポンス（Port）。
module Application.Port.Ingestion.RelinkObservation
    ( RelinkObservationRequest (..)
    , RelinkObservationResponse (..)
    )
where

import Data.Text (Text)


data RelinkObservationRequest = RelinkObservationRequest {
    rloObservation :: Text
    , rloFact :: Text
    -- ^ 新しく対応付ける事実
    , rloReason :: Text
    }
    deriving stock (Eq, Show)


newtype RelinkObservationResponse = RelinkObservationResponse {responseRelinkedObservation :: Text}
    deriving stock (Eq, Show)
