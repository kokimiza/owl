-- | データ暗号化鍵の更新の記録（9.8.4）：リクエストとレスポンス（Port）。
module Application.Port.Membership.RecordDataKeyRotation
    ( RecordDataKeyRotationRequest (..)
    , RecordDataKeyRotationResponse (..)
    )
where

import Data.Word (Word32)


newtype RecordDataKeyRotationRequest = RecordDataKeyRotationRequest {
    rotationNewVersion :: Word32
    }
    deriving stock (Eq, Show)


newtype RecordDataKeyRotationResponse = RecordDataKeyRotationResponse {
    responseVersion :: Word32
    }
    deriving stock (Eq, Show)
