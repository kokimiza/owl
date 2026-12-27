{- | 記録のイベントから、それに要る権限の操作を求める（eyrie の設計書 8.11）。

書くときは、求めた操作を記録に付ける。受け取ったときは、付いている操作が、求め直したものとちょうど同じことを確かめる。
こうすると、「表示名を変えた」と書いた記録に端末の登録を紛れ込ませることも、失効と書いて実は失効させないこともできない。
-}
module Domain.Authority.Recorded
    ( Name (..)
    , nameOf
    , Unmatched (..)
    , requiredBy
    , requiredOf
    , carriesExactly
    )
where

import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, CredentialId, InvitationId, SessionId)
import Domain.Authority
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Device


-- | OWL の記録が主体を指す名前。登録した権限から決まる。同じ名前の登録が、並行して二つできることがある。
data Name
    = DeviceName PeerId
    | PersonName ActorId
    | PasskeyName CredentialId
    | SessionName SessionId
    | InvitationName InvitationId
    | WaiverName
    deriving stock (Eq, Ord, Show)


nameOf :: Subject -> Maybe Name
nameOf = \case
    Device d _ -> Just (DeviceName d)
    Person p _ -> Just (PersonName p)
    Passkey _ c -> Just (PasskeyName c)
    Session _ _ s -> Just (SessionName s)
    Invitation _ i -> Just (InvitationName i)
    Waiver -> Just WaiverName
    RecoveryKey -> Nothing


data Unmatched
    = -- | 有効な登録がない
      NotStanding Name
    | -- | 招待した時点で、招く利用者がまだ登録されていない。招待する側が、同じ記録で登録する
      InvitesNobody InvitationId
    deriving stock (Eq, Show)


requiredBy :: Ord p => Standing p -> DomainEvent -> Either Unmatched [Change p]
requiredBy now = \case
    MembershipEvent event -> byMembership now event
    ActorEvent event -> byRegistry now event
    _ -> Right []


-- | 一つの記録に要る操作のすべて。復旧の鍵を使う記録は、イベントの種類によらず、次の復旧の鍵を一つだけ登録する。
requiredOf :: Ord p => Standing p -> Uses p -> [DomainEvent] -> Either Unmatched [Change p]
requiredOf now uses events = (renewal <>) . concat <$> traverse (requiredBy now) events
    where
        renewal = [successor | any (Set.member Recovery) uses]


-- | 記録に付いている操作が、イベントに要るものと、過不足なく同じ順で並んでいるか。
carriesExactly
    :: Ord p => Standing p -> Uses p -> [DomainEvent] -> [Change p] -> Either Unmatched Bool
carriesExactly now uses events carried = (== carried) <$> requiredOf now uses events


successor :: Change p
successor = EnrollingSuccessor (permissionsOf RecoveryKey)


byMembership :: Ord p => Standing p -> MembershipEvent -> Either Unmatched [Change p]
byMembership now = \case
    OrganizationCreated _ _ d _ _ ->
        Right
            [ enrolling Nothing (Device d Device.Owner)
            , successor
            , enrolling Nothing Waiver
            ]
    PeerInvited {} -> Right []
    PeerInvitationFailed _ -> Right []
    PeerAdded _ d _ _ role -> Right [again d role]
    PeerRoleChanged d role -> changing now (DeviceName d) (Device d role)
    PeerRevoked d _ -> stopping now (DeviceName d)
    DataKeyRotated _ -> Right [HandingKey]
    OwnerRecovered d _ _ _ ->
        Right $
            [ Revoking p
            | (p, permissions) <- Map.toList (active now)
            , Just (Device other _) <- [subjectOf permissions]
            , other /= d
            ]
                <> [again d Device.Owner]
    where
        again d role = enrolling (listToMaybe (foremost now (DeviceName d))) (Device d role)


byRegistry :: Ord p => Standing p -> Person.ActorEvent -> Either Unmatched [Change p]
byRegistry now = \case
    Person.ActorRegistered a _ role -> Right [enrolling Nothing (Person a role)]
    Person.ActorRoleChanged a role -> changing now (PersonName a) (Person a role)
    Person.ActorRetired a _ -> stopping now (PersonName a)
    Person.CredentialAdded a new -> Right [enrolling Nothing (Passkey a (Person.newCredentialId new))]
    Person.CredentialRevoked _ c _ -> stopping now (PasskeyName c)
    Person.ActorCredentialsReset _ cs -> concat <$> traverse (stopping now . PasskeyName) cs
    Person.ApprovalPolicyChanged Person.ApprovalRequired -> stopping now WaiverName
    Person.ApprovalPolicyChanged Person.ApprovalOptional
        | null (standingAs now WaiverName) -> Right [enrolling Nothing Waiver]
        | otherwise -> Right []
    Person.ActorInvited i (Person.ExistingActor a) _ _ -> Right [enrolling Nothing (Invitation a i)]
    Person.ActorInvited i (Person.NewActor _ _) _ _ -> Left (InvitesNobody i)
    -- 使った招待は、使った記録が終わらせる
    Person.ActorJoined i _ -> stopping now (InvitationName i)
    Person.ActorSignedIn start ->
        let
            terms = Person.sessionTerms start
        in
            Right
                [ enrolling
                    Nothing
                    (Session (Person.termsActor terms) (Person.termsPeer terms) (Person.termsSession terms))
                ]
    Person.ActorSignedOut s -> stopping now (SessionName s)


enrolling :: Maybe p -> Subject -> Change p
enrolling before subject = Enrolling (permissionsOf subject) before (holdsKey subject)


-- | 有効な登録をすべて止める。一つでも残すと、止めたはずの主体が書き続ける。
stopping :: Ord p => Standing p -> Name -> Either Unmatched [Change p]
stopping now name = case standingAs now name of
    [] -> Left (NotStanding name)
    valid -> Right [Revoking p | p <- valid]


-- | 権限が増えるなら引き継ぐ登録、増えないなら、有効な登録のすべてから余りを取り上げる。
changing :: Ord p => Standing p -> Name -> Subject -> Either Unmatched [Change p]
changing now name subject = case standingAs now name of
    [] -> Left (NotStanding name)
    valid@(best : _)
        | wanted `Set.isSubsetOf` held best ->
            Right
                [ Withdrawing p surplus
                | p <- valid
                , let
                    surplus = Set.difference (held p) wanted
                , not (Set.null surplus)
                ]
        | otherwise -> Right [enrolling (Just best) subject]
    where
        wanted = permissionsOf subject
        held p = Map.findWithDefault Set.empty p (active now)


standingAs :: Ord p => Standing p -> Name -> [p]
standingAs now = filter (`Map.member` active now) . foremost now


-- | 有効で権限の多いものを先に。同じなら、名前の小さいものを先に。
foremost :: Ord p => Standing p -> Name -> [p]
foremost now name =
    sortOn
        (\p -> (Down (Set.size <$> Map.lookup p (active now)), p))
        [p | (p, permissions) <- Map.toList (enrolled now), (subjectOf permissions >>= nameOf) == Just name]
