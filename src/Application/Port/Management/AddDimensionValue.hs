-- | 分析軸の値の追加（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Management.AddDimensionValue
    ( AddDimensionValueRequest (..)
    , AddDimensionValueResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | @avDimension@ は分析軸（名前か短縮 ID）。
data AddDimensionValueRequest = AddDimensionValueRequest {
    avDimension :: Text
    , avCode :: Text
    , avName :: Text
    , avFrom :: Day
    , avTo :: Maybe Day
    }
    deriving stock (Eq, Show)


newtype AddDimensionValueResponse = AddDimensionValueResponse {responseAddedValue :: Text}
    deriving stock (Eq, Show)
