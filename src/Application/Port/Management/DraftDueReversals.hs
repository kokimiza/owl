-- | 予定の日の来た取崩しをまとめて下書きにする操作（FR-MGT-004）：レスポンス（Port）。
module Application.Port.Management.DraftDueReversals
    ( DraftDueReversalsResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data DraftDueReversalsResponse = DraftDueReversalsResponse {
    responseReversalEntries :: [Text]
    , responsePeriodNotOpen :: [(Text, Day)]
    -- ^ 取崩しの日の会計期間が転記できないので、下書きにしなかった元の仕訳と、取崩しの日
    }
    deriving stock (Eq, Show)
