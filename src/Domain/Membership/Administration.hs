-- | 組織の作成と、構成員の役割の変更・失効・鍵の更新・Owner の復旧の判断。
module Domain.Membership.Administration
    ( createOrganization
    , changePeerRole
    , revokePeer
    , recordDataKeyRotation
    , recoverOwner
    )
where

import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Word (Word32)

import Domain.Membership.Authority
import Domain.Membership.Error
import Domain.Membership.Event
import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.Recovery
import Domain.Membership.State
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


createOrganization
    :: MembershipContext
    -> OrganizationId
    -> OrganizationRootKey
    -> PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> Either [MembershipError] [MembershipEvent]
createOrganization context org root peer signing exchange =
    [OrganizationCreated org root peer signing exchange]
        <$ toEither (check (contextActor context == peer) (ActorNotMember (contextActor context)))


changePeerRole
    :: MembershipContext
    -> PeerId
    -> MemberRole
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
changePeerRole context peer role state =
    toEither $
        validateManager context state
            *> validateUndiverged context
            *> check (isJust target) (PeerNotMember peer)
            *> check (maybe False ((role /=) . memberRole) target) (RoleUnchanged peer)
            *> (if role == Owner then ok () else validateOwnerRemains peer state)
            *> pure [PeerRoleChanged peer role]
    where
        target = currentMember peer state


-- | 失効させ、その端末が読めない新しいデータ暗号化鍵へ同時に進める（9.8.4）。
revokePeer
    :: MembershipContext
    -> PeerId
    -> Reason
    -> Maybe (Id 'KTx)
    -> Word32
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
revokePeer context peer reason trusted version state =
    toEither $
        validateManager context state
            *> validateUndiverged context
            *> check (isJust (currentMember peer state)) (PeerNotMember peer)
            *> validateOwnerRemains peer state
            *> validateNextKeyVersion version state
            *> pure [PeerRevoked peer reason trusted, DataKeyRotated version]


-- | 鍵を配れるのは構成員を管理できる端末だけなので、更新もその端末だけが記録する（MB2）。
recordDataKeyRotation
    :: MembershipContext -> Word32 -> MembershipState -> Either [MembershipError] [MembershipEvent]
recordDataKeyRotation context version state =
    toEither $
        validateManager context state
            *> validateUndiverged context
            *> validateNextKeyVersion version state
            *> pure [DataKeyRotated version]


{- | 復旧の鍵の署名による新しい Owner の登録（9.8.5）。

署名した鍵そのものを記録に書く。その鍵が今の復旧の鍵であることは、記録のある帳簿では
step が使った主体の鍵と比べて確かめ、記録のない帳簿では再生時に組織の鍵と比べる。
-}
recoverOwner
    :: MembershipContext
    -> Organization
    -> PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> OrganizationRootKey
    -> ByteString
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
recoverOwner context org peer signing exchange root signature state =
    toEither $
        validateUndiverged context
            *> validateNewPeer peer signing exchange state
            *> check
                ( verifyRecoveryWith
                    root
                    (organizationId org)
                    (organizationEpoch org)
                    peer
                    signing
                    exchange
                    signature
                )
                RecoverySignatureInvalid
            *> pure [OwnerRecovered peer signing exchange root signature]
