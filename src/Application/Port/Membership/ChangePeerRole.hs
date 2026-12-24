-- | 端末の役割の変更（FR-MEM-002・005）：リクエストとレスポンス（Port）。
module Application.Port.Membership.ChangePeerRole
    ( ChangePeerRoleRequest (..)
    , ChangePeerRoleResponse (..)
    )
where

import Domain.Membership (MemberRole, PeerId)
import Domain.Shared.Epoch (Epoch)


data ChangePeerRoleRequest = ChangePeerRoleRequest {
    changePeer :: PeerId
    , changeRole :: MemberRole
    }
    deriving stock (Eq, Show)


newtype ChangePeerRoleResponse = ChangePeerRoleResponse {responseEpoch :: Epoch}
    deriving stock (Eq, Show)
