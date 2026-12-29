-- | Membership のイベントと、その反映。
module Domain.Membership.Event
    ( MembershipEvent (..)
    , applyEvent
    )
where

import Data.ByteString (ByteString)
import Data.Data (Data)
import Data.Maybe (isNothing)
import Data.Time.Clock (UTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.State
import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose))
import Domain.Shared.Epoch (Epoch (..), nextEpoch)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.Reason (Reason)


data MembershipEvent
    = OrganizationCreated OrganizationId OrganizationRootKey PeerId MemberSigningKey MemberExchangeKey
    | PeerInvited InviteId PeerId UTCTime (Digest 'PeerInvitationPurpose)
    | PeerInvitationFailed InviteId
    | PeerAdded InviteId PeerId MemberSigningKey MemberExchangeKey MemberRole
    | PeerRoleChanged PeerId MemberRole
    | -- | 端末・理由・最後に信頼できる時点の記録（FR-EYR-133。なければ 'Nothing'）
      PeerRevoked PeerId Reason (Maybe (Id 'KTx))
    | DataKeyRotated Word32
    | OwnerRecovered PeerId MemberSigningKey MemberExchangeKey OrganizationRootKey ByteString
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: MembershipState -> MembershipEvent -> MembershipState
applyEvent state = \case
    OrganizationCreated org root peer signing exchange ->
        MembershipState
            ( Just
                Organization {
                    organizationId = org
                    , organizationRoot = root
                    , organizationEpoch = Epoch 1
                    , organizationMembers =
                        Map.singleton peer [newMember peer signing exchange Owner (Epoch 1)]
                    , organizationInvites = Map.empty
                    , organizationDataKeyVersion = 1
                    }
            )
    PeerInvited invite inviter expires secretHash ->
        overOrg
            ( \org ->
                org {
                    organizationInvites =
                        Map.insert
                            invite
                            (Invite invite inviter expires secretHash (InvitePending 0))
                            (organizationInvites org)
                    }
            )
    PeerInvitationFailed invite ->
        overOrg (adjustInvite invite failInvite)
    PeerAdded invite peer signing exchange role ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        Map.insertWith
                            (\new old -> old <> new)
                            peer
                            [newMember peer signing exchange role epoch]
                            (organizationMembers org)
                    , organizationInvites =
                        Map.adjust
                            (\found -> found {inviteOutcome = InviteUsed peer})
                            invite
                            (organizationInvites org)
                    }
    PeerRoleChanged peer role ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        adjustCurrent
                            peer
                            (\member -> member {memberRoles = Map.insert epoch role (memberRoles member)})
                            (organizationMembers org)
                    }
    PeerRevoked peer reason _trusted ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        adjustCurrent
                            peer
                            (\member -> member {memberRevokedAt = Just (epoch, RevokedFor reason)})
                            (organizationMembers org)
                    }
    -- 並行する系列の更新を後から反映しても、版は戻らない
    DataKeyRotated version ->
        overOrg (\org -> org {organizationDataKeyVersion = max version (organizationDataKeyVersion org)})
    OwnerRecovered peer signing exchange _root _signature ->
        overOrg \org ->
            let
                epoch = nextEpoch (organizationEpoch org)
                -- 復旧は、失われた端末が後から現れても受け入れないよう、既存の構成員をすべて失効させる
                revokeAll =
                    Map.map
                        ( map
                            ( \member ->
                                if isNothing (memberRevokedAt member)
                                    then member {memberRevokedAt = Just (epoch, RevokedByRecovery)}
                                    else member
                            )
                        )
            in
                org {
                    organizationEpoch = epoch
                    , organizationMembers =
                        Map.insertWith
                            (\new old -> old <> new)
                            peer
                            [newMember peer signing exchange Owner epoch]
                            (revokeAll (organizationMembers org))
                    }
    where
        overOrg change = MembershipState (change <$> membershipOrg state)
        adjustInvite invite change org =
            org {organizationInvites = Map.adjust change invite (organizationInvites org)}
        failInvite found = case inviteOutcome found of
            InvitePending failures
                | failures + 1 >= maxInvitationFailures ->
                    found {inviteOutcome = InviteInvalidated}
                | otherwise -> found {inviteOutcome = InvitePending (failures + 1)}
            _ -> found
        adjustCurrent peer change =
            Map.adjust
                (map (\member -> if isNothing (memberRevokedAt member) then change member else member))
                peer
