-- | 課税期間の属性の訂正（FR-TXP-002、TP2）：リクエストとレスポンス（Port）。
module Application.Port.Taxpayer.CorrectPeriodProfile
    ( CorrectPeriodProfileRequest (..)
    , ProfileRequest (..)
    , PeriodProfileResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Resolve.Input (PeriodProfileResponse (..), ProfileRequest (..))


data CorrectPeriodProfileRequest = CorrectPeriodProfileRequest {
    cppProfile :: ProfileRequest
    , cppReason :: Text
    }
    deriving stock (Eq, Show)
