-- | 確定できる下書き仕訳の一括確定（設計書 11.2 の @owl post --all-valid@）：リクエストとレスポンス（Port）。
module Application.Port.Journal.PostValidDrafts
    ( PostValidDraftsRequest (..)
    , PostValidDraftsResponse (..)
    )
where

import Data.Text (Text)


-- | 会計期間（@YYYY-MM@）を省けばすべての下書きを対象にする。
newtype PostValidDraftsRequest = PostValidDraftsRequest {pvPeriod :: Maybe Text}
    deriving stock (Eq, Show)


data PostValidDraftsResponse = PostValidDraftsResponse {
    responsePostedDrafts :: [Text]
    , responseRemainingDrafts :: [Text]
    -- ^ 対象のうち、規則により確定できず下書きのまま残したもの
    }
    deriving stock (Eq, Show)
