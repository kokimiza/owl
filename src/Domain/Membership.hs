{- | Membership（組織と端末。設計書 6.22、FR-MEM-*）。

組織（Organization）は鍵と構成員の単位、端末（Peer）は OWL が動作する個々の端末である。
どちらも納税者・帳簿・利用者（Actor）とは別の概念とする。

Epoch は構成員の世代で、組織の作成時は 1。端末の追加・失効・権限の変更は、
その変更を記録した Tx の次の Epoch から効く（変更の Tx 自体は変更前の Epoch で作る）。
Tx の正当性は「Tx を作った時点の Epoch で、その端末が有効だったか」で判定する。
Epoch は書いた端末が選べるので、失効した端末の失効前の Epoch の記録は、失効の Tx か他の有効な端末の
Tx の祖先にあるときだけ受け入れる（FR-MEM-003、DEC-043。判定は Tx DAG を持つ受信の検証が行う）。

招待の秘密そのものはイベントに含めず、ハッシュだけを記録する（6.22.5）。
秘密の照合は 'AddPeer' の判断の中で行い、秘密は Tx に残らない。
-}
module Domain.Membership
    ( Organization
    , OrganizationId
    , PeerId
    , InviteId
    , MemberSigningKey
    , mkMemberSigningKey
    , memberSigningKeyBytes
    , MemberExchangeKey
    , mkMemberExchangeKey
    , memberExchangeKeyBytes
    , OrganizationRootKey
    , mkOrganizationRootKey
    , organizationRootKeyBytes
    , InvitationSecret
    , mkInvitationSecret
    , invitationSecretBytes
    , hashInvitationSecret
    , MemberRole (..)
    , Permission (..)
    , rolePermissions
    , Member
    , memberPeer
    , memberSigningKey
    , memberExchangeKey
    , memberGrantedAt
    , memberRevokedAt
    , Revocation (..)
    , memberRole
    , memberPermissions
    , mkMemberSegment
    , membershipFromSegments
    , Invite
    , inviteIdOf
    , inviteInviter
    , inviteExpiresAt
    , inviteOutcome
    , InviteOutcome (..)
    , MembershipState
    , emptyMembership
    , membershipOrganization
    , membershipEpoch
    , advanceEpoch
    , membershipDataKeyVersion
    , findAllMembers
    , currentMember
    , validAt
    , hasPermissionAt
    , findInvite
    , MembershipContext (..)
    , MembershipCommand (..)
    , MembershipEvent (..)
    , MembershipError (..)
    , decide
    , applyEvent
    , ownerRecoveryMessage
    , verifyOwnerRecovery
    , verifyRecoveryWith
    , OrganizationFounder (..)
    , maxInvitationFailures
    , PairingFailure (..)
    , isCountedFailure
    , invitationLifetime
    , joinedMembershipLifetime
    , provisionalMembership
    , findVouchingInviter
    , nextDataKeyVersion
    , keyRecipients
    , revokedByRecovery
    , findKeyWrapper
    , findTrustedWrapper
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Domain.Membership.Administration
import Domain.Membership.Authority
import Domain.Membership.Error
import Domain.Membership.Event
import Domain.Membership.Invitation
import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.Pairing
import Domain.Membership.Recovery
import Domain.Membership.State
import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose))
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)


-- | 組織を作る最初の端末（公開鍵だけを持つ）。
data OrganizationFounder = OrganizationFounder {
    founderPeer :: PeerId
    , founderRootKey :: OrganizationRootKey
    , founderSigningKey :: MemberSigningKey
    , founderExchangeKey :: MemberExchangeKey
    }
    deriving stock (Data, Eq, Generic, Show)


data MembershipCommand
    = CreateOrganization OrganizationId OrganizationRootKey PeerId MemberSigningKey MemberExchangeKey
    | InvitePeer InviteId UTCTime (Digest 'PeerInvitationPurpose)
    | RecordInvitationFailure InviteId
    | AddPeer InviteId InvitationSecret PeerId MemberSigningKey MemberExchangeKey MemberRole
    | ChangePeerRole PeerId MemberRole
    | -- | 失効と同時に作るデータ暗号化鍵の新しい版（9.8.4）
      RevokePeer PeerId Reason (Maybe (Id 'KTx)) Word32
    | -- | 鍵の更新の記録（新しい版は現在の次の版）
      RecordDataKeyRotation Word32
    | -- | Organization Root 鍵の署名による新しい Owner の登録（9.8.5）
      RecoverOwner PeerId MemberSigningKey MemberExchangeKey OrganizationRootKey ByteString
    deriving stock (Data, Eq, Generic, Show)


decide
    :: MembershipContext
    -> MembershipCommand
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
decide context command state = case (membershipOrg state, command) of
    (Nothing, CreateOrganization org root peer signing exchange) -> createOrganization context org root peer signing exchange
    (Nothing, _) -> Left [OrganizationNotCreated]
    (Just _, CreateOrganization {}) -> Left [OrganizationAlreadyCreated]
    (Just _, InvitePeer invite expires secretHash) -> invitePeer context invite expires secretHash state
    (Just _, RecordInvitationFailure invite) -> recordInvitationFailure context invite state
    (Just _, AddPeer invite secret peer signing exchange role) ->
        addPeer context invite secret peer signing exchange role state
    (Just _, ChangePeerRole peer role) -> changePeerRole context peer role state
    (Just _, RevokePeer peer reason trusted version) -> revokePeer context peer reason trusted version state
    (Just _, RecordDataKeyRotation version) -> recordDataKeyRotation context version state
    (Just org, RecoverOwner peer signing exchange root signature) ->
        recoverOwner context org peer signing exchange root signature state
