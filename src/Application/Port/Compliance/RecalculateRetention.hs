-- | 保存期間の計算し直しの入出力。
module Application.Port.Compliance.RecalculateRetention
    ( RecalculateRetentionRequest (..)
    , RecalculateRetentionResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (PreservationObligation, RetentionStatus)


data RecalculateRetentionRequest = RecalculateRetentionRequest {
    rrObligation :: Text
    , rrReason :: Text
    }
    deriving stock (Eq, Show)


-- | 計算し直した保存義務の短縮 ID と、新しい状態。
data RecalculateRetentionResponse = RecalculateRetentionResponse {
    responseRecalculated :: Text
    , responseNewRetention :: Maybe (PreservationObligation, RetentionStatus)
    }
    deriving stock (Eq, Show)
