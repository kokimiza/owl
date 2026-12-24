-- | 期限を過ぎた保存義務の終了の記録の入出力。
module Application.Port.Compliance.ReleaseObligation
    ( ReleaseObligationRequest (..)
    , ReleaseObligationResponse (..)
    )
where

import Data.Text (Text)


data ReleaseObligationRequest = ReleaseObligationRequest {
    roObligation :: Text
    , roReason :: Text
    }
    deriving stock (Eq, Show)


-- | 終了した保存義務の短縮 ID。
newtype ReleaseObligationResponse = ReleaseObligationResponse {responseReleased :: Text}
    deriving stock (Eq, Show)
