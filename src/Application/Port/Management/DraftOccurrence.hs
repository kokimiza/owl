-- | 定期取引の一つの回の下書き（FR-MGT-003）：リクエストとレスポンス（Port）。
module Application.Port.Management.DraftOccurrence
    ( DraftOccurrenceRequest (..)
    , DraftOccurrenceResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data DraftOccurrenceRequest = DraftOccurrenceRequest {
    doRecurring :: Text
    , doOn :: Day
    , doAmounts :: [(Int, Integer)]
    -- ^ この回だけの、明細の番号ごとの金額（円）
    }
    deriving stock (Eq, Show)


newtype DraftOccurrenceResponse = DraftOccurrenceResponse {responseOccurrenceEntry :: Text}
    deriving stock (Eq, Show)
