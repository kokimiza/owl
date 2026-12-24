-- | 課税期間の属性の記録（FR-TXP-002）：リクエストとレスポンス（Port）。
module Application.Port.Taxpayer.RecordPeriodProfile
    ( RecordPeriodProfileRequest (..)
    , ProfileRequest (..)
    , PeriodProfileResponse (..)
    )
where

import Application.Port.Resolve.Input (PeriodProfileResponse (..), ProfileRequest (..))


newtype RecordPeriodProfileRequest = RecordPeriodProfileRequest {rppProfile :: ProfileRequest}
    deriving stock (Eq, Show)
