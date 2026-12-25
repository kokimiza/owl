-- | 誤って記録した相手方の予定表の取消（FR-SCH-003）：リクエストとレスポンス（Port）。
module Application.Port.Contract.WithdrawCounterpartySchedule
    ( WithdrawCounterpartyScheduleRequest (..)
    , WithdrawCounterpartyScheduleResponse (..)
    )
where

import Data.Text (Text)


data WithdrawCounterpartyScheduleRequest = WithdrawCounterpartyScheduleRequest {
    wsContract :: Text
    , wsNumber :: Int
    , wsReason :: Text
    }
    deriving stock (Eq, Show)


newtype WithdrawCounterpartyScheduleResponse = WithdrawCounterpartyScheduleResponse {responseWithdrawnContract :: Text}
    deriving stock (Eq, Show)
