{- | 届いた、端末と利用者の記録（eyrie の設計書 8.4・8.11）。

権限が足りることと、付いている操作がイベントと合うことは、確かめ終えている。ここでは、中身が正しいかを、書いた者が知っていた
ことだけから決める。知らなかった変更を理由に断らないので、並行した変更は、どちらの順で当てても同じになる。
-}
module Domain.Book.Step.Personnel (checkPersonnel) where

import Control.Monad (unless, when)
import Data.List (sort)
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor (maxInvitationLength)
import Domain.Actor.Approval (maxSessionLength)
import Domain.Actor.Registry
    ( ActorError (..)
    , ActorEvent (..)
    , ActorId
    , BookId
    , InvitationFlaw (..)
    , InvitationId
    , NewCredential (..)
    , PasskeyEvidence (..)
    , SessionFlaw (..)
    , SessionStart (..)
    , SessionTerms (..)
    )
import Domain.Authority hiding (Session)
import Domain.Book (BookError (..))
import Domain.Book.Step.Directory
import Domain.Book.Step.Refusal
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( InviteId
    , MemberExchangeKey
    , MemberSigningKey
    , MembershipError (..)
    , MembershipEvent (..)
    , PeerId
    , maxInvitationFailures
    )
import Domain.Shared.Text (isBlank)


-- | @following@ は、同じ記録の中でそれに続くイベント。
checkPersonnel
    :: Ord c
    => Standpoint c
    -> Maybe BookId
    -> DomainEvent
    -> [DomainEvent]
    -> Directory c
    -> Either Refusal ()
checkPersonnel at book event following directory = case event of
    MembershipEvent e -> checkDevice at e following directory
    ActorEvent e -> checkPerson at book e following directory
    _ -> Right ()


checkDevice
    :: Ord c => Standpoint c -> MembershipEvent -> [DomainEvent] -> Directory c -> Either Refusal ()
checkDevice at event following directory = case event of
    OrganizationCreated {} -> null (on OrganizationPage) `orDevice` OrganizationAlreadyCreated
    PeerInvited i inviter expires _ -> do
        unless (uses at Manage) (Left (LacksPermission Manage))
        unless (usesDevice at inviter) (Left (LacksPermission (DeviceOf inviter)))
        null (on (DeviceInvitePage i)) `orDevice` DuplicateInviteId i
        (writtenAt at < expires && expires <= addUTCTime (24 * 3600) (writtenAt at))
            `orDevice` InviteExpiryInvalid i
    PeerInvitationFailed i -> do
        unless (uses at Manage) (Left (LacksPermission Manage))
        () <$ pending i
    PeerAdded i d signing exchange _ -> do
        expires <- pending i
        (writtenAt at < expires) `orDevice` InviteExpired i
        checkNewDevice d signing exchange
    PeerRoleChanged _ _ -> Right ()
    PeerRevoked _ _ -> checkNewKey
    DataKeyRotated version ->
        (version == maximum (1 : [v | MembershipEvent (DataKeyRotated v) <- on DataKeyPage]) + 1)
            `orDevice` DataKeyVersionInvalid version
    OwnerRecovered d signing exchange _ -> do
        -- 復旧と書けるのは、復旧の鍵を使った記録だけ
        unless (uses at Recovery) (Left (LacksPermission Recovery))
        checkNewDevice d signing exchange
        checkNewKey
    where
        on page = knownOn at page directory
        checkNewKey = unless (or [True | MembershipEvent (DataKeyRotated _) <- following]) (Left KeepsOldKey)
        -- 使われておらず、無効にもなっていない招待の期限
        pending :: InviteId -> Either Refusal UTCTime
        pending i = case [expires | MembershipEvent (PeerInvited _ _ expires _) <- noted] of
            [] -> refuseDevice (InviteNotFound i)
            expires : others
                | or [True | MembershipEvent (PeerAdded {}) <- noted] -> refuseDevice (InviteAlreadyUsed i)
                | length [() | MembershipEvent (PeerInvitationFailed _) <- noted] >= maxInvitationFailures ->
                    refuseDevice (InviteInvalidatedError i)
                -- 出した端末が失効したら、招待も使えない。復旧は、それまでの端末をすべて失効させる
                | Set.disjoint (hostsOf at i directory) (Map.keysSet (active (standingOf at))) ->
                    refuseDevice (InviteInvalidatedError i)
                | otherwise -> Right (foldl' min expires others)
            where
                noted = on (DeviceInvitePage i)
        checkNewDevice :: PeerId -> MemberSigningKey -> MemberExchangeKey -> Either Refusal ()
        checkNewDevice d signing exchange = do
            not (holdsNow at (DeviceOf d)) `orDevice` PeerAlreadyRegistered d
            not (any (usesEither signing exchange) (knownDeviceEvents at directory)) `orDevice` PeerKeyReused d
        usesEither signing exchange = \case
            MembershipEvent (OrganizationCreated _ _ _ s x) -> s == signing || x == exchange
            MembershipEvent (PeerAdded _ _ s x _) -> s == signing || x == exchange
            MembershipEvent (OwnerRecovered _ s x _) -> s == signing || x == exchange
            _ -> False


checkPerson
    :: Ord c
    => Standpoint c
    -> Maybe BookId
    -> ActorEvent
    -> [DomainEvent]
    -> Directory c
    -> Either Refusal ()
checkPerson at book event following directory = case event of
    ActorRegistered _ name _ -> not (isBlank name) `orPerson` EmptyActorName
    ActorRoleChanged _ _ -> Right ()
    ActorRetired _ _ -> Right ()
    CredentialAdded a new -> do
        not (isBlank (newCredentialLabel new)) `orPerson` EmptyCredentialLabel
        checkRegistered a
    CredentialRevoked a c _ -> holdsNow at (PasskeyOf a c) `orPerson` UnknownCredential c
    ActorCredentialsReset a cs -> do
        unless (uses at Recovery) (Left (LacksPermission Recovery))
        when
            (sort cs /= keysOf a)
            (Left (DecidedOtherwise (ActorEvent event) [ActorEvent (ActorCredentialsReset a (keysOf a))]))
        (length (keysAddedTo a) == 1) `orPerson` RecoveryNotAuthorized
    ApprovalPolicyChanged _ -> Right ()
    ActorInvited i a _ expires -> do
        null (on (InvitationPage i)) `orPerson` InvitationAlreadyIssued i
        (writtenAt at < expires && diffUTCTime expires (writtenAt at) <= maxInvitationLength)
            `orPerson` InvitationInvalid InvitationPeriodInvalid
        checkRegistered a
    ActorInvitationWithdrawn _ _ -> Right ()
    ActorJoined i _ -> do
        expires <- maximumOf [e | ActorEvent (ActorInvited _ _ _ e) <- on (InvitationPage i)]
        (writtenAt at < expires) `orPerson` InvitationInvalid InvitationExpired
        case invitedAs i of
            a : _ -> (length (keysAddedTo a) == 1) `orPerson` InvitationInvalid TargetMismatch
            [] -> refusePerson (InvitationInvalid InvitationUnknown)
    -- 登録と同じ重さなので、承認が任意の帳簿でも、Owner の端末と Owner のパスキーを求める
    ActorJoiningConfirmed i c _ -> do
        unless (uses at Manage) (Left (LacksPermission Manage))
        when (Set.null (ownersApprovingIn (usedBy at))) (Left (LacksPermission Approve))
        let
            confirmed =
                [ a
                | (from, (a, new)) <- Map.toList (Map.findWithDefault Map.empty i (joinings directory))
                , isKnown at from
                , newCredentialId new == c
                ]
        not (null confirmed) `orPerson` InvitationInvalid InvitationUnknown
        any (holdsNow at . (`PasskeyOf` c)) confirmed `orPerson` UnknownCredential c
    ActorSignedIn (SessionStart terms evidence) -> do
        null (on (SessionPage (termsSession terms))) `orPerson` SessionAlreadyStarted (termsSession terms)
        ( Just (termsBook terms) == book
                && usesDevice at (termsPeer terms)
                && termsStartedAt terms == writtenAt at
                && uses at (PasskeyOf (termsActor terms) (evidenceCredential evidence))
            )
            `orPerson` SessionInvalid SessionTermsMismatch
        ( termsStartedAt terms < termsExpiresAt terms
                && diffUTCTime (termsExpiresAt terms) (termsStartedAt terms) <= maxSessionLength
            )
            `orPerson` SessionInvalid SessionPeriodInvalid
    ActorSignedOut _ -> Right ()
    where
        on page = knownOn at page directory
        -- 登録していない利用者に鍵だけを足すと、後でその番号を登録したときに、知らない人の鍵が付いている
        checkRegistered a =
            (holdsNow at (PersonOf a) || or [True | ActorEvent (ActorRegistered _ _ _) <- on (PersonPage a)])
                `orPerson` UnknownActor a
        keysAddedTo :: ActorId -> [NewCredential]
        keysAddedTo a = [new | ActorEvent (CredentialAdded b new) <- following, a == b]
        keysOf a = sort [c | permissions <- validNow at, PasskeyOf b c <- Set.toList permissions, a == b]
        invitedAs :: InvitationId -> [ActorId]
        invitedAs i = [a | InvitedAs a j <- Set.toList (usedIn (usedBy at)), i == j]
        maximumOf = \case
            [] -> refusePerson (InvitationInvalid InvitationUnknown)
            e : es -> Right (foldl' min e es)


validNow :: Standpoint c -> [Set.Set Permission]
validNow = Map.elems . active . standingOf


-- | 書いた時点で、その権限を持つ有効な主体がいるか。
holdsNow :: Standpoint c -> Permission -> Bool
holdsNow at permission = any (Set.member permission) (validNow at)


orDevice :: Bool -> MembershipError -> Either Refusal ()
orDevice ok problem = unless ok (refuseDevice problem)


orPerson :: Bool -> ActorError -> Either Refusal ()
orPerson ok problem = unless ok (refusePerson problem)


refuseDevice :: MembershipError -> Either Refusal a
refuseDevice problem = Left (NotAllowed [BookMembershipError problem])


refusePerson :: ActorError -> Either Refusal a
refusePerson problem = Left (NotAllowed [BookActorError problem])
