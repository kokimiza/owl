-- | 日付と明細が同じ仕訳を、別の取引だと確かめる（FR-JNL-013）：リクエストとレスポンス（Port）。
module Application.Port.Journal.DistinguishEntries
    ( DistinguishEntriesRequest (..)
    , DistinguishEntriesResponse (..)
    )
where

import Data.Text (Text)


data DistinguishEntriesRequest = DistinguishEntriesRequest {
    deEntries :: [Text]
    , deReason :: Text
    }
    deriving stock (Eq, Show)


newtype DistinguishEntriesResponse = DistinguishEntriesResponse {responseDistinguished :: [Text]}
    deriving stock (Eq, Show)
