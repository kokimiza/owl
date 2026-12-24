-- | ラベルを付ける（FR-VER-001、設計書 6.14.1）：リクエストとレスポンス（Port）。
module Application.Port.History.AttachLabel
    ( AttachLabelRequest (..)
    , AttachLabelResponse (..)
    )
where

import Data.Text (Text)


data AttachLabelRequest = AttachLabelRequest {
    alName :: Text
    , alTx :: Maybe Text
    -- ^ 付ける Tx。省けば帳簿の今の末端
    }
    deriving stock (Eq, Show)


data AttachLabelResponse = AttachLabelResponse {
    responseLabel :: Text
    , responseLabelledTx :: Text
    -- ^ 付けた Tx（帳簿内で一意な表示形式）
    }
    deriving stock (Eq, Show)
