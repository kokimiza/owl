-- | 定期取引の金額の変更（FR-MGT-003）：リクエストとレスポンス（Port）。
module Application.Port.Management.ChangeRecurringAmount
    ( ChangeRecurringAmountRequest (..)
    , ChangeRecurringAmountResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data ChangeRecurringAmountRequest = ChangeRecurringAmountRequest {
    craRecurring :: Text
    , craFrom :: Day
    , craAmounts :: [(Int, Integer)]
    , craReason :: Text
    }
    deriving stock (Eq, Show)


newtype ChangeRecurringAmountResponse = ChangeRecurringAmountResponse {responseRepriced :: Text}
    deriving stock (Eq, Show)
