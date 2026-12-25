-- | 予定の回と仕訳の対応付けの取消（FR-SCH-006）：リクエストとレスポンス（Port）。
module Application.Port.Contract.UnmatchPayment
    ( UnmatchPaymentRequest (..)
    , UnmatchPaymentResponse (..)
    )
where

import Data.Text (Text)

import Domain.Contract.Schedule (LineKey)


data UnmatchPaymentRequest = UnmatchPaymentRequest {
    upContract :: Text
    , upPayment :: LineKey
    , upEntry :: Text
    , upReason :: Text
    }
    deriving stock (Eq, Show)


newtype UnmatchPaymentResponse = UnmatchPaymentResponse {responseUnmatchedContract :: Text}
    deriving stock (Eq, Show)
