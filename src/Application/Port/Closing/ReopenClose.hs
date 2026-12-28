-- | 締めの再開（FR-CLS-018）：リクエストとレスポンス（Port）。
module Application.Port.Closing.ReopenClose
    ( ReopenCloseRequest (..)
    , ReopenCloseResponse (..)
    )
where

import Data.Text (Text)


data ReopenCloseRequest = ReopenCloseRequest {
    roClose :: Text
    , roReason :: Text
    , roKnowsFiled :: Bool
    -- ^ 申告済みの期間であることを知って再開する
    }
    deriving stock (Eq, Show)


newtype ReopenCloseResponse = ReopenCloseResponse {responseReopenedClose :: Text}
    deriving stock (Eq, Show)
