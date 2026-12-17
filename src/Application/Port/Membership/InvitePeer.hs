-- | 端末の招待の発行（FR-MEM-001、6.22.4）：リクエストとレスポンス（Port）。
module Application.Port.Membership.InvitePeer
    ( InvitePeerRequest (..)
    , InvitePeerResponse (..)
    )
where

import Data.Time.Clock (UTCTime)

import Domain.Membership (InviteId)
import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose))


data InvitePeerRequest = InvitePeerRequest {
    inviteExpiresAt :: UTCTime
    , inviteSecretHash :: Digest 'PeerInvitationPurpose
    }
    deriving stock (Eq, Show)


newtype InvitePeerResponse = InvitePeerResponse {responseInvite :: InviteId}
    deriving stock (Eq, Show)
