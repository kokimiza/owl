{- | 記録のイベントから、それに要る権限の操作を求める（eyrie の設計書 8.11）。

書くときは、求めた操作を記録に付ける。受け取ったときは、付いている操作が、求め直したものとちょうど同じことを確かめる。
こうすると、「表示名を変えた」と書いた記録に端末の登録を紛れ込ませることも、失効と書いて実は失効させないこともできない。
-}
module Domain.Authority.Recorded
    ( Name (..)
    , nameOf
    , standingAs
    , enrolledAs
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
import Domain.Authority.Carried
import Domain.Authority.Key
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
    | -- | 引き継ぐ登録の、公開鍵が分からない
      KeyUnknown Name
    deriving stock (Eq, Show)


-- | 鍵の受け渡しのほかの、一つのイベントに要る操作。
requiredBy :: Ord p => Basis p -> DomainEvent -> Either Unmatched [Demand p]
requiredBy basis = \case
    MembershipEvent event -> byMembership basis event
    ActorEvent event -> byRegistry basis event
    _ -> Right []


{- | 一つの記録に要る操作のすべて。復旧の鍵を使う記録は、イベントの種類によらず、次の復旧の鍵を一つだけ登録する。

鍵の受け渡しは最後に置く。端末か復旧の鍵を登録したら、書いた者が持つ鍵のすべてを渡し直す。渡さないと、足した端末と、次に
復旧した端末が、過去の記録を読めない。渡す相手は、どの鍵でも同じである（'audience'）。

復旧の鍵を使う記録は、鍵の更新を書いていなくても、新しい鍵を渡す。使い終えた復旧の鍵の秘密は、誰が持っているか分からない。それに
渡した記録の鍵では、もう書けない（FR-EYR-131）ので、新しい鍵がなければ、その記録も続きも書けない。
-}
requiredOf :: Ord p => Basis p -> [DomainEvent] -> Either Unmatched [Demand p]
requiredOf basis events = do
    changes <- (renewal <>) . concat <$> traverse (requiredBy basis) events
    let
        everyone = audience basis (map changeIn changes)
        arrives = or [True | EnrolledAlong _ <- Set.toList everyone]
        held = [name | (name, among) <- Map.toAscList (holders basis), any (`Set.member` among) (writer basis)]
    pure
        ( changes
            <> [Exactly (Carried (HandingKey name everyone) Nothing) | arrives, name <- held]
            <> [NewKeyTo everyone | recovering || any startsKey events]
        )
    where
        recovering = any (Set.member Recovery) (used basis)
        renewal = [NewSuccessor | recovering]
        startsKey = \case
            MembershipEvent (DataKeyRotated _) -> True
            MembershipEvent (OrganizationCreated {}) -> True
            _ -> False
        -- どの鍵を渡すかは、相手を決めるのに要らない
        changeIn = \case
            Exactly carried -> change carried
            NewSuccessor -> successor
            NewKeyTo _ -> successor


{- | 記録に付いている操作が、イベントに要るものと、過不足なく同じ順で並んでいるか。

断られた記録で登録された主体の失効だけは、後ろに添えてよい。その主体はどのイベントにも現れないので、ほかに止める方法がない。
-}
carriesExactly
    :: Ord p => Basis p -> [DomainEvent] -> [Carried p] -> Either Unmatched Bool
carriesExactly basis events carried = matches carried <$> requiredOf basis events
    where
        matches (c : cs) (d : ds) = satisfies basis c d && matches cs ds
        matches cs ds = null ds && all stopsLingering cs
        stopsLingering = \case
            Carried (Revoking p) Nothing -> Map.member p (lingering basis)
            _ -> False


successor :: Change p
successor = EnrollingSuccessor (permissionsOf RecoveryKey)


byMembership :: Ord p => Basis p -> MembershipEvent -> Either Unmatched [Demand p]
byMembership basis = \case
    OrganizationCreated _ root d signing _ ->
        Right
            [ again d Device.Owner signing
            , Exactly (Carried successor (Just (RecoveryVerifier root)))
            , enrolling Nothing Waiver Nothing
            ]
    PeerInvited {} -> Right []
    PeerInvitationFailed _ -> Right []
    PeerAdded _ d signing _ role -> Right [again d role signing]
    PeerRoleChanged d role -> changing basis (DeviceName d) (Device d role)
    PeerRevoked d _ _ -> do
        devices <- stopping basis (DeviceName d)
        let
            gone = [p | Exactly (Carried (Revoking p) _) <- devices]
        pure
            ( devices
                <> [plainly (Revoking i) | i <- openInvitations, any (`elem` gone) (Map.lookup i (issuers basis))]
            )
    DataKeyRotated _ -> Right []
    OwnerRecovered d signing _ _ _ ->
        Right $
            [ plainly (Revoking p)
            | (p, permissions) <- Map.toList (active now)
            , Just (Device other _) <- [subjectOf permissions]
            , other /= d
            ]
                <> [ plainly (Revoking p)
                   | (p, permissions) <- Map.toList (lingering basis)
                   , Just (Device _ _) <- [subjectOf permissions]
                   ]
                <> [again d Device.Owner signing]
                <> map (plainly . Revoking) openInvitations
    where
        now = standing basis
        -- 端末の招待は主体ではない。出した端末の登録が有効かを、"Domain.Book.Step.Personnel" で確かめる
        openInvitations =
            [ p
            | (p, permissions) <- Map.toList (active now) <> Map.toList (lingering basis)
            , Just (Invitation _ _) <- [subjectOf permissions]
            ]
        again d role signing =
            enrolling
                (listToMaybe (foremost now (DeviceName d)))
                (Device d role)
                (Just (DeviceVerifier signing))


byRegistry :: Ord p => Basis p -> Person.ActorEvent -> Either Unmatched [Demand p]
byRegistry basis = \case
    Person.ActorRegistered a _ role -> Right [enrolling Nothing (Person a role) Nothing]
    Person.ActorRoleChanged a role -> changing basis (PersonName a) (Person a role)
    Person.ActorRetired a _ -> stopping basis (PersonName a)
    Person.CredentialAdded a new ->
        Right
            [ enrolling
                Nothing
                (Passkey a (Person.newCredentialId new))
                (Just (PasskeyVerifier (Person.newCredentialKey new)))
            ]
    Person.CredentialRevoked _ c _ -> stopping basis (PasskeyName c)
    Person.ActorCredentialsReset _ cs -> concat <$> traverse (stopping basis . PasskeyName) cs
    Person.ApprovalPolicyChanged Person.ApprovalRequired -> stopping basis WaiverName
    Person.ApprovalPolicyChanged Person.ApprovalOptional
        | null (standingAs now WaiverName) -> Right [enrolling Nothing Waiver Nothing]
        | otherwise -> Right []
    Person.ActorInvited i a key _ -> Right [enrolling Nothing (Invitation a i) (Just (InvitationVerifier key))]
    Person.ActorInvitationWithdrawn i _ -> stopping basis (InvitationName i)
    -- 使った招待は、使った記録が終わらせる
    Person.ActorJoined i _ -> stopping basis (InvitationName i)
    Person.ActorJoiningConfirmed {} -> Right []
    Person.ActorSignedIn start ->
        let
            terms = Person.sessionTerms start
        in
            Right
                [ enrolling
                    Nothing
                    (Session (Person.termsActor terms) (Person.termsPeer terms) (Person.termsSession terms))
                    Nothing
                ]
    Person.ActorSignedOut s -> stopping basis (SessionName s)
    where
        now = standing basis


enrolling :: Maybe p -> Subject -> Maybe VerifyingKey -> Demand p
enrolling before subject = Exactly . Carried (Enrolling (permissionsOf subject) before (proofOf subject))


plainly :: Change p -> Demand p
plainly one = Exactly (Carried one Nothing)


-- | 有効な登録をすべて止める。一つでも残すと、止めたはずの主体が書き続ける。断られた記録で登録された主体も、一緒に止める。
stopping :: Ord p => Basis p -> Name -> Either Unmatched [Demand p]
stopping basis name = case standingAs (standing basis) name <> lingeringAs basis name of
    [] -> Left (NotStanding name)
    valid -> Right [plainly (Revoking p) | p <- valid]


{- | 権限が増えるなら引き継ぐ登録、増えないなら、有効な登録のすべてから余りを取り上げる。引き継ぐ登録の公開鍵は、元と同じで
なければならない。違えてよいと、役割を変えたと書いて、別の者の端末にすり替えられる。
-}
changing :: Ord p => Basis p -> Name -> Subject -> Either Unmatched [Demand p]
changing basis name subject = case standingAs now name of
    [] -> Left (NotStanding name)
    valid@(best : _)
        | wanted `Set.isSubsetOf` held best ->
            Right
                [ plainly (Withdrawing p surplus)
                | p <- valid
                , let
                    surplus = Set.difference (held p) wanted
                , not (Set.null surplus)
                ]
        | proofOf subject == Keyless -> Right [enrolling (Just best) subject Nothing]
        | otherwise -> case Map.lookup best (verifiers basis) of
            Nothing -> Left (KeyUnknown name)
            key -> Right [enrolling (Just best) subject key]
    where
        now = standing basis
        wanted = permissionsOf subject
        held p = Map.findWithDefault Set.empty p (active now)


standingAs :: Ord p => Standing p -> Name -> [p]
standingAs now = filter (`Map.member` active now) . foremost now


-- | 登録のある主体。有効かどうかは問わない。失効した登録と、登録がまだ届いていないことを分けるために使う。
enrolledAs :: Ord p => Standing p -> Name -> [p]
enrolledAs = foremost


lingeringAs :: Basis p -> Name -> [p]
lingeringAs basis name =
    [ p
    | (p, permissions) <- Map.toList (lingering basis)
    , (subjectOf permissions >>= nameOf) == Just name
    ]


-- | 有効で権限の多いものを先に。同じなら、名前の小さいものを先に。
foremost :: Ord p => Standing p -> Name -> [p]
foremost now name =
    sortOn
        (\p -> (Down (Set.size <$> Map.lookup p (active now)), p))
        [p | (p, permissions) <- Map.toList (enrolled now), (subjectOf permissions >>= nameOf) == Just name]
