-- | 招待による端末の登録（FR-MEM-001・005、6.22.4）：リクエストとレスポンス（Port）。
module Application.Port.Membership.AddPeer
    ( AddPeerRequest (..)
    , AddPeerResponse (..)
    )
where

import Domain.Membership
    ( InvitationSecret
    , InviteId
    , MemberExchangeKey
    , MemberRole
    , MemberSigningKey
    , PeerId
    )
import Domain.Shared.Epoch (Epoch)


data AddPeerRequest = AddPeerRequest {
    addInvite :: InviteId
    , addSecret :: InvitationSecret
    , addPeerId :: PeerId
    , addSigningKey :: MemberSigningKey
    , addExchangeKey :: MemberExchangeKey
    , addRole :: MemberRole
    }
    deriving stock (Eq, Show)


newtype AddPeerResponse = AddPeerResponse {responseEpoch :: Epoch}
    deriving stock (Eq, Show)
