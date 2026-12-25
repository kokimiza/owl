-- | 定期取引の停止（FR-MGT-003）：リクエストとレスポンス（Port）。
module Application.Port.Management.StopRecurring
    ( StopRecurringRequest (..)
    , StopRecurringResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data StopRecurringRequest = StopRecurringRequest {
    srRecurring :: Text
    , srFrom :: Day
    -- ^ この日から発生しない
    , srReason :: Text
    }
    deriving stock (Eq, Show)


newtype StopRecurringResponse = StopRecurringResponse {responseStopped :: Text}
    deriving stock (Eq, Show)
