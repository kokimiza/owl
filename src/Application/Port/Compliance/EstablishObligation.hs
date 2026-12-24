-- | 証憑の保存義務の記録と保存期間の計算の入出力。
module Application.Port.Compliance.EstablishObligation
    ( EstablishObligationRequest (..)
    , EstablishObligationResponse (..)
    )
where

import Data.Text (Text)

import Domain.Preservation (ObligationInput, PreservationObligation, RetentionStatus)


data EstablishObligationRequest = EstablishObligationRequest {
    eoEvidence :: Text
    , eoPeriod :: Text
    -- ^ 課税期間
    , eoInput :: ObligationInput
    }
    deriving stock (Eq, Show)


-- | 記録した保存義務の短縮 ID と、その状態（期限と規則の版を持つ）。
data EstablishObligationResponse = EstablishObligationResponse {
    responseObligation :: Text
    , responseRetention :: Maybe (PreservationObligation, RetentionStatus)
    }
    deriving stock (Eq, Show)
