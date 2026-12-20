-- | 期限の完了記録の取消（FR-DLN-005）：リクエストとレスポンス（Port）。
module Application.Port.Deadline.ReopenDeadline
    ( ReopenDeadlineRequest (..)
    , ReopenDeadlineResponse (..)
    )
where

import Data.Text (Text)


data ReopenDeadlineRequest = ReopenDeadlineRequest {
    rdDeadline :: Text
    , rdReason :: Text
    }
    deriving stock (Eq, Show)


newtype ReopenDeadlineResponse = ReopenDeadlineResponse {responseReopenedDeadline :: Text}
    deriving stock (Eq, Show)
