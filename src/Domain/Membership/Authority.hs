-- | 構成員を変えてよいかの検証（権限・分岐・鍵の使い回し・最後の Owner）。
module Domain.Membership.Authority
    ( MembershipContext (..)
    , validateMember
    , validateManager
    , validateUndiverged
    , validateNewPeer
    , validateOwnerRemains
    , validateNextKeyVersion
    )
where

import Data.Data (Data)
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Domain.Membership.Error
import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.State
import Domain.Shared.Validation


-- | 判断の文脈：操作する端末・現在時刻・分岐しているか（MB4）。
data MembershipContext = MembershipContext {
    contextActor :: PeerId
    , contextNow :: UTCTime
    , contextDiverged :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 操作する端末が現在の構成員である。
validateMember :: MembershipContext -> MembershipState -> Validation [MembershipError] ()
validateMember context state =
    check (isJust (currentMember (contextActor context) state)) (ActorNotMember (contextActor context))


-- | 操作する端末が構成員を管理できる（MB2）。
validateManager :: MembershipContext -> MembershipState -> Validation [MembershipError] ()
validateManager context state =
    validateMember context state
        *> check
            (hasPermissionAt (contextActor context) ManageMembership (membershipEpoch state) state)
            (ActorCannotManageMembership (contextActor context))


-- | 分岐している間は構成員を変えない（MB4）。
validateUndiverged :: MembershipContext -> Validation [MembershipError] ()
validateUndiverged context = check (not (contextDiverged context)) MembershipDiverged


-- | まだ構成員でない端末で、鍵が以前に使われていない（MB3）。
validateNewPeer
    :: PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> MembershipState
    -> Validation [MembershipError] ()
validateNewPeer peer signing exchange state =
    check (isNothing (currentMember peer state)) (PeerAlreadyRegistered peer)
        *> check (not (any usesKey (findAllMembers state))) (PeerKeyReused peer)
    where
        usesKey member = memberSigningKey member == signing || memberExchangeKey member == exchange


-- | この端末を外しても Owner が残る（MB1）。
validateOwnerRemains :: PeerId -> MembershipState -> Validation [MembershipError] ()
validateOwnerRemains peer state = check (activeOwners /= [peer]) (LastOwner peer)
    where
        activeOwners =
            [ memberPeer member
            | member <- findAllMembers state
            , isNothing (memberRevokedAt member)
            , memberRole member == Owner
            ]


-- | データ暗号化鍵の版は一つずつ進める。
validateNextKeyVersion :: Word32 -> MembershipState -> Validation [MembershipError] ()
validateNextKeyVersion version state =
    check (version == membershipDataKeyVersion state + 1) (DataKeyVersionInvalid version)
