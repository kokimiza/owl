-- | 分析軸の使用停止（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Management.DeactivateDimension
    ( DeactivateDimensionRequest (..)
    , DeactivateDimensionResponse (..)
    )
where

import Data.Text (Text)


data DeactivateDimensionRequest = DeactivateDimensionRequest {
    ddDimension :: Text
    , ddReason :: Text
    }
    deriving stock (Eq, Show)


newtype DeactivateDimensionResponse = DeactivateDimensionResponse {responseDeactivatedDimension :: Text}
    deriving stock (Eq, Show)
