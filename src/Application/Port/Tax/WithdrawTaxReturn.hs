-- | 誤って記録した申告の取下げ（FR-AMD-004）：リクエストとレスポンス（Port）。
module Application.Port.Tax.WithdrawTaxReturn
    ( WithdrawTaxReturnRequest (..)
    , WithdrawTaxReturnResponse (..)
    )
where

import Data.Text (Text)


data WithdrawTaxReturnRequest = WithdrawTaxReturnRequest {
    wrReturn :: Text
    , wrReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawTaxReturnResponse = WithdrawTaxReturnResponse {responseWithdrawnReturn :: Text}
    deriving stock (Eq, Show)
