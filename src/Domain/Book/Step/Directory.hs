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
    , notedOn
    , deviceEvents
    , knownDeviceEvents
    , hostsOf
    , exchangeKeys
    , joinings
    )
where

import Data.Foldable (fold, toList)
import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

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
import Domain.Authority (Permission (DeviceOf))
import Domain.Book.Step.Standpoint
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( InviteId
    , MemberExchangeKey
    , MemberSigningKey
    , MembershipEvent (..)
    , PeerId
    )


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


data Directory c = Directory {
    pages :: Map Page (Map c [DomainEvent])
    , hosts :: !(Map InviteId (Map c (Set (Enrolled c))))
    {- ^ 端末の招待ごとの、出した端末の登録。端末の名前は、失効の後に登録し直せるので、名前では見分けられない。
    招待以外では同じ表を引き継ぐ。未評価の分岐が過去の Directory を保持し続けないよう正格にする。
    -}
    }
    deriving stock (Eq, Show)


noDirectory :: Directory c
noDirectory = Directory Map.empty Map.empty


writeDown :: Ord c => Standpoint c -> DomainEvent -> Directory c -> Directory c
writeDown at event directory =
    Directory {
        pages = foldl' note (pages directory) (pagesOf event)
        , hosts = case event of
            MembershipEvent (PeerInvited i inviter _ _) ->
                Map.insertWith
                    (Map.unionWith Set.union)
                    i
                    (Map.singleton from (enrolledAs inviter))
                    (hosts directory)
            _ -> hosts directory
        }
    where
        from = self at
        enrolledAs d = Map.keysSet (Map.filter (Set.member (DeviceOf d)) (usedBy at))
        note kept page = Map.insertWith (Map.unionWith (flip (<>))) page (Map.singleton from [event]) kept


pagesOf :: DomainEvent -> [Page]
pagesOf = \case
    MembershipEvent event -> case event of
        OrganizationCreated _ _ d _ _ -> [OrganizationPage, DevicePage d]
        PeerInvited i _ _ _ -> [DeviceInvitePage i]
        PeerInvitationFailed i -> [DeviceInvitePage i]
        PeerAdded i d _ _ _ -> [DeviceInvitePage i, DevicePage d]
        PeerRoleChanged d _ -> [DevicePage d]
        PeerRevoked d _ _ -> [DevicePage d]
        DataKeyRotated _ -> [DataKeyPage]
        OwnerRecovered d _ _ _ _ -> [DevicePage d]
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
knownOn at = notedOn (isKnown at)


-- | 当てはまる記録が書いた、その見出しのイベント。
notedOn :: (c -> Bool) -> Page -> Directory c -> [DomainEvent]
notedOn isIncluded page directory = maybe [] (notedIn isIncluded) (Map.lookup page (pages directory))


-- | 書いた者が知っていた、すべての端末のイベント。
knownDeviceEvents :: Eq c => Standpoint c -> Directory c -> [DomainEvent]
knownDeviceEvents at = deviceEvents (isKnown at)


deviceEvents :: (c -> Bool) -> Directory c -> [DomainEvent]
deviceEvents isIncluded directory =
    [event | (DevicePage _, noted) <- Map.toList (pages directory), event <- notedIn isIncluded noted]


-- | 書いた者が知っていた、その端末の招待を出した端末の登録。
hostsOf :: Ord c => Standpoint c -> InviteId -> Directory c -> Set (Enrolled c)
hostsOf at i directory =
    fold
        (Map.filterWithKey (\from _ -> isKnown at from) (Map.findWithDefault Map.empty i (hosts directory)))


{- | 端末の署名の鍵ごとの、記録の鍵を渡すための公開鍵。登録した主体の公開鍵で引く。

端末の名前では引かない。同じ名前の端末の、別の登録の鍵で包むと、渡す相手が違ってしまう。
-}
exchangeKeys :: Directory c -> Map MemberSigningKey (Set MemberExchangeKey)
exchangeKeys directory =
    Map.fromListWith
        Set.union
        [ (signing, Set.singleton exchange)
        | (DevicePage _, noted) <- Map.toList (pages directory)
        , MembershipEvent event <- concat (toList noted)
        , (signing, exchange) <- case event of
            OrganizationCreated _ _ _ signing exchange -> [(signing, exchange)]
            PeerAdded _ _ signing exchange _ -> [(signing, exchange)]
            OwnerRecovered _ signing exchange _ _ -> [(signing, exchange)]
            _ -> []
        ]


-- | 招待ごとの、使った記録と、招いた利用者に足したパスキー。一つの記録が一つの招待で足せるパスキーは、一つだけである。
joinings :: Ord c => Directory c -> Map InvitationId (Map c (ActorId, NewCredential))
joinings directory =
    Map.fromList
        [ ( i
          , Map.mapMaybe
                (listToMaybe . addedTo invited)
                (Map.restrictKeys adding (Map.keysSet (Map.filter joins noted)))
          )
        | (InvitationPage i, noted) <- Map.toList (pages directory)
        , let
            invited = [a | events <- toList noted, ActorEvent (ActorInvited _ a _ _) <- events]
        ]
    where
        adding = Map.unionsWith (<>) [noted | (PasskeyPage _, noted) <- Map.toList (pages directory)]
        joins events = or [True | ActorEvent (ActorJoined _ _) <- events]
        addedTo invited events = [(a, new) | ActorEvent (CredentialAdded a new) <- events, a `elem` invited]


notedIn :: (c -> Bool) -> Map c [DomainEvent] -> [DomainEvent]
notedIn isIncluded = concat . toList . Map.filterWithKey (\from _ -> isIncluded from)
