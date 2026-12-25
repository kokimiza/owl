-- | 招待と、招待による端末の追加の判断（9.10.3）。
module Domain.Membership.Invitation
    ( invitePeer
    , recordInvitationFailure
    , addPeer
    )
where

import Data.Maybe (isNothing)
import Data.Time.Clock (UTCTime, addUTCTime)

import Domain.Membership.Authority
import Domain.Membership.Error
import Domain.Membership.Event
import Domain.Membership.Key
import Domain.Membership.Member
import Domain.Membership.State
import Domain.Shared.Digest (Digest, HashPurpose (PeerInvitationPurpose))
import Domain.Shared.Validation


invitePeer
    :: MembershipContext
    -> InviteId
    -> UTCTime
    -> Digest 'PeerInvitationPurpose
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
invitePeer context invite expires secretHash state =
    toEither $
        validateManager context state
            *> validateUndiverged context
            *> check (isNothing (findInvite invite state)) (DuplicateInviteId invite)
            *> check
                (contextNow context < expires && expires <= addUTCTime (24 * 3600) (contextNow context))
                (InviteExpiryInvalid invite)
            *> pure [PeerInvited invite (contextActor context) expires secretHash]


-- | 秘密が違ったことを数える。期限が過ぎた招待でも数える。
recordInvitationFailure
    :: MembershipContext -> InviteId -> MembershipState -> Either [MembershipError] [MembershipEvent]
recordInvitationFailure context invite state =
    toEither $
        validateManager context state
            *> either failed (const (ok ())) (pendingInvite invite state)
            *> pure [PeerInvitationFailed invite]


addPeer
    :: MembershipContext
    -> InviteId
    -> InvitationSecret
    -> PeerId
    -> MemberSigningKey
    -> MemberExchangeKey
    -> MemberRole
    -> MembershipState
    -> Either [MembershipError] [MembershipEvent]
addPeer context invite secret peer signing exchange role state =
    toEither $
        validateManager context state
            *> validateUndiverged context
            *> either failed (const (ok ())) usable
            *> check
                (either (const False) ((hashInvitationSecret secret ==) . inviteSecretHash) usable)
                (InvitationSecretMismatch invite)
            *> validateNewPeer peer signing exchange state
            *> pure [PeerAdded invite peer signing exchange role]
    where
        usable = usableInvite (contextNow context) invite state


-- | まだ使われておらず、無効にもなっていない招待。なければその理由。
pendingInvite :: InviteId -> MembershipState -> Either MembershipError Invite
pendingInvite invite state = case findInvite invite state of
    Nothing -> Left (InviteNotFound invite)
    Just found -> case inviteOutcome found of
        InviteUsed _ -> Left (InviteAlreadyUsed invite)
        InviteInvalidated -> Left (InviteInvalidatedError invite)
        InvitePending _ -> Right found


-- | 'pendingInvite' のうち、期限の前のもの。
usableInvite :: UTCTime -> InviteId -> MembershipState -> Either MembershipError Invite
usableInvite now invite state = do
    found <- pendingInvite invite state
    if now < inviteExpiresAt found then Right found else Left (InviteExpired invite)


failed :: MembershipError -> Validation [MembershipError] a
failed = failure . pure
