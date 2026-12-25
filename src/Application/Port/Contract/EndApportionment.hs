-- | 途中の解約による期間配分の終わり（FR-SCH-008）：リクエストとレスポンス（Port）。
module Application.Port.Contract.EndApportionment
    ( EndApportionmentRequest (..)
    , EndApportionmentResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)


data EndApportionmentRequest = EndApportionmentRequest {
    eaContract :: Text
    , eaNumber :: Int
    , eaEndedOn :: Day
    -- ^ サービスを受けなくなった最初の日
    , eaRefund :: Integer
    -- ^ 返された（返した）額。なければ 0
    , eaReason :: Text
    }
    deriving stock (Eq, Show)


data EndApportionmentResponse = EndApportionmentResponse {
    responseEndedContract :: Text
    , responseEndedApportionment :: Int
    }
    deriving stock (Eq, Show)
