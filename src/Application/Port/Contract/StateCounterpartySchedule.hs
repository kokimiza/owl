-- | 相手方の返済予定表の記録（FR-SCH-003）：リクエストとレスポンス（Port）。
module Application.Port.Contract.StateCounterpartySchedule
    ( StateCounterpartyScheduleRequest (..)
    , StatedPaymentInput (..)
    , StateCounterpartyScheduleResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)


data StateCounterpartyScheduleRequest = StateCounterpartyScheduleRequest {
    csContract :: Text
    , csEvidence :: Text
    , csMadeOn :: Day
    -- ^ 相手方が予定表を作った日
    , csPayments :: NonEmpty StatedPaymentInput
    }
    deriving stock (Eq, Show)


-- | 予定表の一行。金額は円。
data StatedPaymentInput = StatedPaymentInput {
    spNumber :: Int
    , spDueOn :: Day
    , spPrincipal :: Integer
    , spInterest :: Integer
    , spRemaining :: Maybe Integer
    }
    deriving stock (Eq, Show)


data StateCounterpartyScheduleResponse = StateCounterpartyScheduleResponse {
    responseStatedContract :: Text
    , responseStatedSchedule :: Int
    }
    deriving stock (Eq, Show)
