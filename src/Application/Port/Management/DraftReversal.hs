-- | 期首の取崩しの下書き（FR-MGT-004）：リクエストとレスポンス（Port）。
module Application.Port.Management.DraftReversal
    ( DraftReversalRequest (..)
    , DraftReversalResponse (..)
    )
where

import Data.Text (Text)


-- | 見越・繰延を計上した仕訳。
newtype DraftReversalRequest = DraftReversalRequest {drvEntry :: Text}
    deriving stock (Eq, Show)


newtype DraftReversalResponse = DraftReversalResponse {responseReversalEntry :: Text}
    deriving stock (Eq, Show)
