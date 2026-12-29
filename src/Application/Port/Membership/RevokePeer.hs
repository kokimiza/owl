-- | 端末の失効（FR-MEM-003・004・005）：リクエストとレスポンス（Port）。
module Application.Port.Membership.RevokePeer
    ( RevokePeerRequest (..)
    , RevokePeerResponse (..)
    )
where

import Data.Word (Word32)

import Domain.Membership (PeerId)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)


data RevokePeerRequest = RevokePeerRequest {
    revokePeerId :: PeerId
    , revokeReason :: Reason
    , revokeTrustedUntil :: Maybe (Id 'KTx)
    , revokeNewKeyVersion :: Word32
    }
    deriving stock (Eq, Show)


newtype RevokePeerResponse = RevokePeerResponse {responseEpoch :: Epoch}
    deriving stock (Eq, Show)
