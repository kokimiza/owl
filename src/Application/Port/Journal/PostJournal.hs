-- | 仕訳の転記（FR-JNL-001）：リクエストとレスポンス（Port）。
module Application.Port.Journal.PostJournal
    ( PostJournalRequest (..)
    , PostJournalResponse (..)
    )
where

import Data.Text (Text)


data PostJournalRequest = PostJournalRequest {
    pjEntry :: Text
    , pjAcknowledgedDuplicates :: [Text]
    -- ^ 日付と明細が同じだが、別の取引だと確かめた仕訳
    , pjDistinctReason :: Maybe Text
    -- ^ 別の取引だと言える理由。確かめた仕訳があれば必須
    }
    deriving stock (Eq, Show)


newtype PostJournalResponse = PostJournalResponse {responsePostedEntry :: Text}
    deriving stock (Eq, Show)
