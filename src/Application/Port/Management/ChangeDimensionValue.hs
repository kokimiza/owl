-- | 分析軸の値の変更（FR-MGT-001）：リクエストとレスポンス（Port）。
module Application.Port.Management.ChangeDimensionValue
    ( ChangeDimensionValueRequest (..)
    , ChangeDimensionValueResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data ChangeDimensionValueRequest = ChangeDimensionValueRequest {
    cvDimension :: Text
    , cvValue :: Text
    -- ^ 今の値（コード・名称・短縮 ID）
    , cvCode :: Maybe Text
    -- ^ 省いた項目は、今の内容のままにする
    , cvName :: Maybe Text
    , cvFrom :: Maybe Day
    , cvTo :: Maybe (Maybe Day)
    -- ^ @Just Nothing@ は、終わりの日をなくす
    , cvReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeDimensionValueResponse = ChangeDimensionValueResponse {responseChangedValue :: Text}
    deriving stock (Eq, Show)
