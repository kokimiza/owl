-- | 繰上返済の記録（FR-SCH-005）：リクエストとレスポンス（Port）。
module Application.Port.Contract.RecordPrepayment
    ( RecordPrepaymentRequest (..)
    , RecordPrepaymentResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Contract.Schedule (PrepaymentInterest)


data RecordPrepaymentRequest = RecordPrepaymentRequest {
    rpContract :: Text
    , rpPaidOn :: Day
    , rpAmount :: Integer
    , rpReducedPayment :: Maybe Integer
    -- ^ 毎回の額を減らすなら、合意した新しい額。なければ毎回の額を保つ（期間が短くなる）
    , rpInterest :: PrepaymentInterest
    , rpReason :: Text
    }
    deriving stock (Eq, Show)


newtype RecordPrepaymentResponse = RecordPrepaymentResponse {responsePrepaidContract :: Text}
    deriving stock (Eq, Show)
