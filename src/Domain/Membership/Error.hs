-- | 構成員の変更の失敗。
module Domain.Membership.Error
    ( MembershipError (..)
    )
where

import Data.Data (Data)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Domain.Membership.Key


data MembershipError
    = OrganizationAlreadyCreated
    | OrganizationNotCreated
    | -- | 操作する端末が構成員でない、または失効している
      ActorNotMember PeerId
    | -- | ManageMembership を持たない（MB2）
      ActorCannotManageMembership PeerId
    | -- | 分岐中の構成員の変更（MB4）
      MembershipDiverged
    | DuplicateInviteId InviteId
    | InviteNotFound InviteId
    | InviteAlreadyUsed InviteId
    | InviteInvalidatedError InviteId
    | InviteExpired InviteId
    | InvitationSecretMismatch InviteId
    | InviteExpiryInvalid InviteId
    | PeerAlreadyRegistered PeerId
    | PeerNotMember PeerId
    | -- | 以前に使われた鍵の再利用（MB3）
      PeerKeyReused PeerId
    | -- | 最後の Owner は失効・降格できない（MB1）
      LastOwner PeerId
    | RoleUnchanged PeerId
    | DataKeyVersionInvalid Word32
    | RecoverySignatureInvalid
    deriving stock (Data, Eq, Generic, Show)
