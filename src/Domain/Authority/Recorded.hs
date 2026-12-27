{- | 記録のイベントから、それに要る権限の操作を求める（eyrie の設計書 8.11）。

書くときは、求めた操作を記録に付ける。受け取ったときは、付いている操作が、求め直したものとちょうど同じことを確かめる。
こうすると、「表示名を変えた」と書いた記録に端末の登録を紛れ込ませることも、失効と書いて実は失効させないこともできない。
-}
module Domain.Authority.Recorded
    ( Name (..)
    , Roster (..)
    , Unmatched (..)
    , Required
    , requiredBy
    , requiredOf
    , carriesExactly
    )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, CredentialId, InvitationId, SessionId)
import Domain.Authority
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..), PeerId)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Device


-- | OWL の記録が主体を指す名前。同じ名前の登録が、並行して二つできることがある。
data Name
    = DeviceName PeerId
    | PersonName ActorId
    | PasskeyName CredentialId
    | SessionName SessionId
    | InvitationName InvitationId
    | WaiverName
    deriving stock (Eq, Ord, Show)


-- | 記録を書いた時点で知っていた登録と、有効な主体の権限。
data Roster p = Roster {
    enrolledAs :: Map Name (Set p)
    , holding :: Map p (Set Permission)
    }


data Unmatched
    = -- | 有効な登録がない
      NotStanding Name
    | -- | 招待した時点で、招く利用者がまだ登録されていない。招待する側が、同じ記録で登録する
      InvitesNobody InvitationId
    deriving stock (Eq, Show)


-- | 操作と、新しい登録ならその名前。
type Required p = [(Maybe Name, Change p)]


requiredBy :: Ord p => Roster p -> DomainEvent -> Either Unmatched (Required p)
requiredBy roster = \case
    MembershipEvent event -> byMembership roster event
    ActorEvent event -> byRegistry roster event
    _ -> Right []


-- | 一つの記録に要る操作のすべて。復旧の鍵を使う記録は、イベントの種類によらず、次の復旧の鍵を一つだけ登録する。
requiredOf :: Ord p => Roster p -> Uses p -> [DomainEvent] -> Either Unmatched (Required p)
requiredOf roster uses events = (renewal <>) . concat <$> traverse (requiredBy roster) events
    where
        renewal = [successor | any (Set.member Recovery) uses]


-- | 記録に付いている操作が、イベントに要るものと、過不足なく同じ順で並んでいるか。
carriesExactly
    :: Ord p => Roster p -> Uses p -> [DomainEvent] -> [Change p] -> Either Unmatched Bool
carriesExactly roster uses events carried = (== carried) . map snd <$> requiredOf roster uses events


successor :: (Maybe Name, Change p)
successor = (Nothing, EnrollingSuccessor (permissionsOf RecoveryKey))


byMembership :: Ord p => Roster p -> MembershipEvent -> Either Unmatched (Required p)
byMembership roster = \case
    OrganizationCreated _ _ d _ _ ->
        Right
            [ enrolling (DeviceName d) Nothing (Device d Device.Owner)
            , successor
            , enrolling WaiverName Nothing Waiver
            ]
    PeerInvited {} -> Right []
    PeerInvitationFailed _ -> Right []
    PeerAdded _ d _ _ role -> Right [again d role]
    PeerRoleChanged d role -> changing roster (DeviceName d) (Device d role)
    PeerRevoked d _ -> stopping roster (DeviceName d)
    DataKeyRotated _ -> Right [(Nothing, HandingKey)]
    OwnerRecovered d _ _ _ ->
        Right $
            [ (Nothing, Revoking p)
            | (p, permissions) <- Map.toList (holding roster)
            , Just (Device other _) <- [subjectOf permissions]
            , other /= d
            ]
                <> [again d Device.Owner]
    where
        again d role = enrolling (DeviceName d) (listToMaybe (foremost roster (DeviceName d))) (Device d role)


byRegistry :: Ord p => Roster p -> Person.ActorEvent -> Either Unmatched (Required p)
byRegistry roster = \case
    Person.ActorRegistered a _ role -> Right [enrolling (PersonName a) Nothing (Person a role)]
    Person.ActorRoleChanged a role -> changing roster (PersonName a) (Person a role)
    Person.ActorRetired a _ -> stopping roster (PersonName a)
    Person.CredentialAdded a new -> Right [enrolling (PasskeyName (Person.newCredentialId new)) Nothing (Passkey a)]
    Person.CredentialRevoked _ c _ -> stopping roster (PasskeyName c)
    Person.ActorCredentialsReset _ cs -> concat <$> traverse (stopping roster . PasskeyName) cs
    Person.ApprovalPolicyChanged Person.ApprovalRequired -> stopping roster WaiverName
    Person.ApprovalPolicyChanged Person.ApprovalOptional
        | null (standingAs roster WaiverName) -> Right [enrolling WaiverName Nothing Waiver]
        | otherwise -> Right []
    Person.ActorInvited i (Person.ExistingActor a) _ _ -> Right [enrolling (InvitationName i) Nothing (Invitation a)]
    Person.ActorInvited i (Person.NewActor _ _) _ _ -> Left (InvitesNobody i)
    -- 使った招待は、使った記録が終わらせる
    Person.ActorJoined i _ -> stopping roster (InvitationName i)
    Person.ActorSignedIn start ->
        let
            terms = Person.sessionTerms start
        in
            Right
                [ enrolling
                    (SessionName (Person.termsSession terms))
                    Nothing
                    (Session (Person.termsActor terms) (Person.termsPeer terms))
                ]
    Person.ActorSignedOut s -> stopping roster (SessionName s)


enrolling :: Name -> Maybe p -> Subject -> (Maybe Name, Change p)
enrolling name before subject = (Just name, Enrolling (permissionsOf subject) before (holdsKey subject))


-- | 有効な登録をすべて止める。一つでも残すと、止めたはずの主体が書き続ける。
stopping :: Ord p => Roster p -> Name -> Either Unmatched (Required p)
stopping roster name = case standingAs roster name of
    [] -> Left (NotStanding name)
    standing -> Right [(Nothing, Revoking p) | p <- standing]


-- | 権限が増えるなら引き継ぐ登録、増えないなら、有効な登録のすべてから余りを取り上げる。
changing :: Ord p => Roster p -> Name -> Subject -> Either Unmatched (Required p)
changing roster name subject = case standingAs roster name of
    [] -> Left (NotStanding name)
    standing@(best : _)
        | wanted `Set.isSubsetOf` held best ->
            Right
                [ (Nothing, Withdrawing p surplus)
                | p <- standing
                , let
                    surplus = Set.difference (held p) wanted
                , not (Set.null surplus)
                ]
        | otherwise -> Right [enrolling name (Just best) subject]
    where
        wanted = permissionsOf subject
        held p = Map.findWithDefault Set.empty p (holding roster)


standingAs :: Ord p => Roster p -> Name -> [p]
standingAs roster = filter (`Map.member` holding roster) . foremost roster


-- | 有効で権限の多いものを先に。同じなら、名前の小さいものを先に。
foremost :: Ord p => Roster p -> Name -> [p]
foremost roster name =
    sortOn (\p -> (Down (Set.size <$> Map.lookup p (holding roster)), p)) $
        Set.toList (Map.findWithDefault Set.empty name (enrolledAs roster))
