-- | 期限の完了記録（FR-DLN-005）：リクエストとレスポンス（Port）。期限は一覧に示す識別子で指す。
module Application.Port.Deadline.CompleteDeadline
    ( CompleteDeadlineRequest (..)
    , CompleteDeadlineResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data CompleteDeadlineRequest = CompleteDeadlineRequest {
    cdDeadline :: Text
    , cdCompletedOn :: Day
    , cdNote :: Maybe Text
    }
    deriving stock (Eq, Show)


newtype CompleteDeadlineResponse = CompleteDeadlineResponse {responseCompletedDeadline :: Text}
    deriving stock (Eq, Show)
