-- | 分析軸の登録（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Management.RegisterDimension
    ( RegisterDimensionRequest (..)
    , RegisterDimensionResponse (..)
    )
where

import Data.Text (Text)


data RegisterDimensionRequest = RegisterDimensionRequest {
    rdName :: Text
    }
    deriving stock (Eq, Show)


newtype RegisterDimensionResponse = RegisterDimensionResponse {responseDimension :: Text}
    deriving stock (Eq, Show)
