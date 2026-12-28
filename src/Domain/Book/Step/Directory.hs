{- | 端末と利用者の名簿。名前・鍵・期限・理由など、権限の状態（"Domain.Authority"）にないものを引く。

有効かどうかは、ここには置かない。解決で外した分岐の失効は、名簿には入らないが、権限の状態では効いている。

並行した変更はどれも統合する（eyrie の設計書 8.4）ので、記録ごとにイベントをそのまま控える。当てた順で変わる値を持たない。
-}
module Domain.Book.Step.Directory
    ( Directory
    , noDirectory
    , Page (..)
    , writeDown
    , knownOn
    , knownDeviceEvents
    , joinings
    )
where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry
    ( ActorEvent (..)
    , ActorId
    , CredentialId
    , InvitationId
    , NewCredential (..)
    , SessionId
    , SessionStart (..)
    , SessionTerms (..)
    )
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..))
import Domain.Membership (InviteId, MembershipEvent (..), PeerId)


-- | 名簿の、一つの見出し。
data Page
    = OrganizationPage
    | DataKeyPage
    | DevicePage PeerId
    | DeviceInvitePage InviteId
    | PolicyPage
    | PersonPage ActorId
    | PasskeyPage CredentialId
    | InvitationPage InvitationId
    | SessionPage SessionId
    deriving stock (Eq, Ord, Show)


newtype Directory c = Directory (Map Page (Map c [DomainEvent]))
    deriving stock (Eq, Show)


noDirectory :: Directory c
noDirectory = Directory Map.empty


writeDown :: Ord c => c -> DomainEvent -> Directory c -> Directory c
writeDown from event (Directory pages) = Directory (foldl' note pages (pagesOf event))
    where
        note kept page = Map.insertWith (Map.unionWith (flip (<>))) page (Map.singleton from [event]) kept


pagesOf :: DomainEvent -> [Page]
pagesOf = \case
    MembershipEvent event -> case event of
        OrganizationCreated _ _ d _ _ -> [OrganizationPage, DevicePage d]
        PeerInvited i _ _ _ -> [DeviceInvitePage i]
        PeerInvitationFailed i -> [DeviceInvitePage i]
        PeerAdded i d _ _ _ -> [DeviceInvitePage i, DevicePage d]
        PeerRoleChanged d _ -> [DevicePage d]
        PeerRevoked d _ -> [DevicePage d]
        DataKeyRotated _ -> [DataKeyPage]
        OwnerRecovered d _ _ _ -> [DevicePage d]
    ActorEvent event -> case event of
        ActorRegistered a _ _ -> [PersonPage a]
        ActorRoleChanged a _ -> [PersonPage a]
        ActorRetired a _ -> [PersonPage a]
        CredentialAdded _ new -> [PasskeyPage (newCredentialId new)]
        CredentialRevoked _ c _ -> [PasskeyPage c]
        ActorCredentialsReset _ cs -> map PasskeyPage cs
        ApprovalPolicyChanged _ -> [PolicyPage]
        ActorInvited i _ _ _ -> [InvitationPage i]
        ActorInvitationWithdrawn i _ -> [InvitationPage i]
        ActorJoined i _ -> [InvitationPage i]
        ActorJoiningConfirmed i _ _ -> [InvitationPage i]
        ActorSignedIn start -> [SessionPage (termsSession (sessionTerms start))]
        ActorSignedOut s -> [SessionPage s]
    _ -> []


-- | 書いた者が知っていた、その見出しのイベント。同じ記録の中で先に書いたものを含む。
knownOn :: Eq c => Standpoint c -> Page -> Directory c -> [DomainEvent]
knownOn at page (Directory pages) = maybe [] (knownIn at) (Map.lookup page pages)


-- | 書いた者が知っていた、すべての端末のイベント。
knownDeviceEvents :: Eq c => Standpoint c -> Directory c -> [DomainEvent]
knownDeviceEvents at (Directory pages) =
    [event | (DevicePage _, noted) <- Map.toList pages, event <- knownIn at noted]


-- | 招待ごとの、使った記録と、招いた利用者に足したパスキー。一つの記録が一つの招待で足せるパスキーは、一つだけである。
joinings :: Ord c => Directory c -> Map InvitationId (Map c (ActorId, NewCredential))
joinings (Directory pages) =
    Map.fromList
        [ ( i
          , Map.mapMaybe
                (listToMaybe . addedTo invited)
                (Map.restrictKeys adding (Map.keysSet (Map.filter joins noted)))
          )
        | (InvitationPage i, noted) <- Map.toList pages
        , let
            invited = [a | events <- toList noted, ActorEvent (ActorInvited _ a _ _) <- events]
        ]
    where
        adding = Map.unionsWith (<>) [noted | (PasskeyPage _, noted) <- Map.toList pages]
        joins events = or [True | ActorEvent (ActorJoined _ _) <- events]
        addedTo invited events = [(a, new) | ActorEvent (CredentialAdded a new) <- events, a `elem` invited]


knownIn :: Eq c => Standpoint c -> Map c [DomainEvent] -> [DomainEvent]
knownIn at = concat . toList . Map.filterWithKey (\from _ -> isKnown at from)
