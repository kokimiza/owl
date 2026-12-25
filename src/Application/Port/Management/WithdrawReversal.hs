-- | 期首の取崩しの予定の取りやめ（FR-MGT-004）：リクエストとレスポンス（Port）。
module Application.Port.Management.WithdrawReversal
    ( WithdrawReversalRequest (..)
    , WithdrawReversalResponse (..)
    )
where

import Data.Text (Text)


data WithdrawReversalRequest = WithdrawReversalRequest {
    wrvEntry :: Text
    , wrvReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawReversalResponse = WithdrawReversalResponse {responseWithdrawnFrom :: Text}
    deriving stock (Eq, Show)
