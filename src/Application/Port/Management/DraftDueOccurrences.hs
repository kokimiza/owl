-- | 発生日の来た回をまとめて下書きにする操作（FR-MGT-003）：リクエストとレスポンス（Port）。
module Application.Port.Management.DraftDueOccurrences
    ( DraftDueOccurrencesRequest (..)
    , DraftDueOccurrencesResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


-- | この日までの回。省けば今日。
newtype DraftDueOccurrencesRequest = DraftDueOccurrencesRequest {
    ddThrough :: Maybe Day
    }
    deriving stock (Eq, Show)


data DraftDueOccurrencesResponse = DraftDueOccurrencesResponse {
    responseDueEntries :: [Text]
    , responseWithoutAmount :: [(Text, Day)]
    -- ^ 金額が決まっていないので下書きにしなかった回
    }
    deriving stock (Eq, Show)
