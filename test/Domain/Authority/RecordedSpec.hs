-- | 記録のイベントから求めた権限の操作が、OWL の今の登録簿と同じ結果になること（eyrie の設計書 8.11）。
module Domain.Authority.RecordedSpec (spec) where

import Control.Monad (guard)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry
    ( ActorEvent (..)
    , ActorId
    , ActorRegistry
    , ApprovalPolicy (..)
    , CredentialId
    , InvitationTarget (..)
    , NewCredential (..)
    )
import Domain.Authority
import Domain.Authority.Recorded
import Domain.Event (DomainEvent (..))
import Domain.Membership
    ( MemberRole (..)
    , MembershipEvent (..)
    , MembershipState
    , PeerId
    , currentMember
    , emptyMembership
    , memberRole
    , membershipEpoch
    )
import Domain.Shared.Epoch (genesisEpoch)
import Support.Fixtures (assured, checkedNow, mkId, why)
import Support.PasskeyFixture (testPublicKey)

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Membership


type Held = (Roster Int, Int)


-- | 求めた操作を、そのまま当てる。
applied :: Held -> Required Int -> Held
applied = foldl' \(Roster names held, n) (name, change) -> case change of
    Enrolling permissions _ _ ->
        ( Roster
            (maybe id (\x -> Map.insertWith Set.union x (Set.singleton n)) name names)
            (Map.insert n permissions held)
        , n + 1
        )
    EnrollingSuccessor permissions -> (Roster names (Map.insert n permissions held), n + 1)
    Revoking p -> (Roster names (Map.delete p held), n)
    Withdrawing p taken -> (Roster names (Map.adjust (`Set.difference` taken) p held), n)
    HandingKey -> (Roster names held, n)


data Book = Book {
    members :: MembershipState
    , registry :: ActorRegistry
    , roster :: Held
    , ever :: Map Int (Set Permission)
    -- ^ これまでのすべての登録が、登録したときに与えた権限
    }


devices :: [PeerId]
devices = map mkId [1 .. 4]


people :: [ActorId]
people = map mkId [11 .. 14]


keys :: [CredentialId]
keys = [assured (Person.mkCredentialId (BS.singleton k)) | k <- [1 .. 8]]


-- | 1 番の端末と 11 番の利用者は Owner のまま動かさない。すべてを承認する。
founded :: Book
founded =
    foldl'
        (\b e -> either (error . show) id (recorded b e))
        (Book emptyMembership (Person.emptyRegistry (mkId 90)) (Roster Map.empty Map.empty, 0) Map.empty)
        [ MembershipEvent
            ( OrganizationCreated
                (mkId 90)
                (assured (Membership.mkOrganizationRootKey key32))
                (mkId 1)
                signing
                exchange
            )
        , ActorEvent (ActorRegistered (mkId 11) "alice" Person.Owner)
        , ActorEvent
            ( CredentialAdded
                (mkId 11)
                (NewCredential (assured (Person.mkCredentialId "alice")) testPublicKey "phone")
            )
        ]


key32 :: BS.ByteString
key32 = BS.replicate 32 9


signing :: Membership.MemberSigningKey
signing = assured (Membership.mkMemberSigningKey key32)


exchange :: Membership.MemberExchangeKey
exchange = assured (Membership.mkMemberExchangeKey key32)


recorded :: Book -> DomainEvent -> Either Unmatched Book
recorded b event = do
    required <- requiredBy (fst (roster b)) event
    let
        epoch = membershipEpoch (members b)
        grownRoster = applied (roster b) required
        next = b {roster = grownRoster, ever = Map.union (ever b) (holding (fst grownRoster))}
    pure case event of
        MembershipEvent e -> next {members = Membership.applyEvent (members b) e}
        ActorEvent e ->
            next {
                registry = Person.applyEvent epoch e (registry b)
                , members = Membership.advanceEpoch (members b)
                }
        _ -> next


-- | いまの帳簿で書けるイベント。
following :: Book -> Gen DomainEvent
following b =
    oneof
        $ map pure
        $ [ MembershipEvent (PeerAdded (mkId 80) d signing exchange role)
          | d <- others
          , isNothing (roleOf d)
          , role <- roles
          ]
            <> [ MembershipEvent (PeerRoleChanged d role)
               | d <- others
               , Just now <- [roleOf d]
               , role <- roles
               , role /= now
               ]
            <> [MembershipEvent (PeerRevoked d why) | d <- others, Just _ <- [roleOf d]]
            <> [ ActorEvent (ActorRegistered p "someone" role)
               | p <- guests
               , isNothing (Person.findActor p (registry b))
               , role <- [minBound ..]
               ]
            <> [ ActorEvent (ActorRoleChanged p role)
               | p <- standingGuests
               , role <- [minBound ..]
               , personRole b p /= Just role
               ]
            <> [ActorEvent (ActorRetired p why) | p <- standingGuests]
            <> [ ActorEvent (CredentialAdded p (NewCredential c testPublicKey "phone"))
               | p <- standingGuests
               , c <- keys
               , isNothing (Person.findCredentialOwner c (registry b))
               ]
            <> [ActorEvent (CredentialRevoked p c why) | p <- standingGuests, c <- keysOf b p]
            <> [ActorEvent (ApprovalPolicyChanged policy) | policy <- [minBound ..], policy /= policyOf b]
    where
        others = drop 1 devices
        guests = drop 1 people
        standingGuests = [p | p <- guests, Just _ <- [personRole b p]]
        roles = [Owner, Bookkeeper, Viewer]
        roleOf d = memberRole <$> currentMember d (members b)


personRole :: Book -> ActorId -> Maybe Person.ActorRole
personRole b p = do
    person <- Person.findActor p (registry b)
    guard (isNothing (Person.actorRetirement person))
    Person.roleAt (membershipEpoch (members b)) person


keysOf :: Book -> ActorId -> [CredentialId]
keysOf b p =
    [ Person.credentialId c
    | Just a <- [Person.findActor p (registry b)]
    , c <- Person.findCredentials a
    , isNothing (Person.credentialRevocation c)
    ]


policyOf :: Book -> ApprovalPolicy
policyOf b = Person.policyAt (membershipEpoch (members b)) (registry b)


-- | 有効な主体の一覧。同じ名前の登録がいくつあっても、広い方で数える。
subjectsIn :: Held -> Set (Set Permission)
subjectsIn (Roster names held, _) =
    Set.fromList
        [ Set.unions standing
        | (name, ps) <- Map.toList names
        , notASession name
        , let
            standing = [permissions | p <- Set.toList ps, Just permissions <- [Map.lookup p held]]
        , not (null standing)
        ]
    where
        notASession = \case
            SessionName _ -> False
            _ -> True


expected :: Book -> Set (Set Permission)
expected b =
    Set.fromList
        $ map permissionsOf
        $ [Device d (memberRole m) | d <- devices, Just m <- [currentMember d (members b)]]
            <> [Person p role | p <- people, Just role <- [personRole b p]]
            <> [Passkey p | p <- people, _ <- keysOf b p]
            <> [Waiver | policyOf b == ApprovalOptional]


grown :: Int -> Gen (Either String [(Book, DomainEvent, Book)])
grown n = go n founded
    where
        go 0 _ = pure (Right [])
        go k b = do
            event <- following b
            case recorded b event of
                Left problem -> pure (Left (show (event, problem)))
                Right next -> fmap ((b, event, next) :) <$> go (k - 1) next


spec :: Spec
spec = describe "Domain.Authority.Recorded" do
    it "どの順に登録・変更・失効しても、有効な端末・利用者・パスキー・方針は、OWL の登録簿と同じ" $
        forAllBlind (grown 25) \case
            Left problem -> counterexample problem False
            Right steps ->
                conjoin
                    [ counterexample (show event) (subjectsIn (roster next) === expected next)
                    | (_, event, next) <- steps
                    ]

    it "求めた操作は、Owner の端末と Owner のパスキーがあれば、すべて許される" $
        forAllBlind (grown 25) \case
            Left problem -> counterexample problem False
            Right steps ->
                conjoin
                    [ counterexample (show (event, change)) (mayChange (Standing (holding r) (ever b)) uses change)
                    | (b, event, _) <- steps
                    , let
                        (r, _) = roster b
                    , Right required <- [requiredBy r event]
                    , (_, change) <- required
                    ]

    it "並行して二度登録された端末を失効させると、どちらの登録も止める" do
        let
            twice =
                Roster
                    (Map.singleton (DeviceName (mkId 2)) (Set.fromList [1 :: Int, 2]))
                    (Map.fromList [(1, device Bookkeeper), (2, device Owner)])
            device = permissionsOf . Device (mkId 2)
        map snd <$> requiredBy twice (MembershipEvent (PeerRevoked (mkId 2) why))
            `shouldBe` Right [Revoking 2, Revoking 1]
        map snd <$> requiredBy twice (MembershipEvent (PeerRoleChanged (mkId 2) Viewer))
            `shouldBe` Right [Withdrawing 2 (Set.fromList [Write, Manage]), Withdrawing 1 (Set.singleton Write)]

    it "もう有効でない主体を止める記録や変える記録は、操作に直せない" do
        let
            (r, _) = roster founded
        for_
            [ (MembershipEvent (PeerRevoked (mkId 2) why), DeviceName (mkId 2))
            , (MembershipEvent (PeerRoleChanged (mkId 2) Owner), DeviceName (mkId 2))
            , (ActorEvent (ActorRetired (mkId 12) why), PersonName (mkId 12))
            , (ActorEvent (ActorSignedOut (mkId 70)), SessionName (mkId 70))
            ]
            \(event, name) -> void' (requiredBy r event) `shouldBe` Left (NotStanding name)

    it "復旧は、ほかの端末をすべて失効させ、新しい端末を Owner にする" do
        let
            (r, _) =
                applied
                    (roster founded)
                    ( either
                        (error . show)
                        id
                        ( requiredBy
                            (fst (roster founded))
                            (MembershipEvent (PeerAdded (mkId 80) (mkId 2) signing exchange Owner))
                        )
                    )
        map snd <$> requiredBy r (MembershipEvent (OwnerRecovered (mkId 3) signing exchange "signature"))
            `shouldSatisfy` \case
                Right [Revoking 0, Revoking 5, Enrolling permissions Nothing True] ->
                    permissions == permissionsOf (Device (mkId 3) Owner)
                _ -> False

    it "書かれたイベントに要らない操作を紛れ込ませた記録と、要る操作を省いた記録を見分ける" do
        let
            (r, _) = roster founded
            owner = Map.singleton 0 (permissionsOf (Device (mkId 1) Owner))
            adding = MembershipEvent (PeerAdded (mkId 80) (mkId 2) signing exchange Bookkeeper)
            smuggled role = Enrolling (permissionsOf (Device (mkId 3) role)) Nothing True
            right = Enrolling (permissionsOf (Device (mkId 2) Bookkeeper)) Nothing True
            carries = carriesExactly r owner
        carries [adding] [right] `shouldBe` Right True
        carries [adding] [right, smuggled Owner] `shouldBe` Right False
        carries [adding] [Enrolling (permissionsOf (Device (mkId 2) Owner)) Nothing True]
            `shouldBe` Right False
        carries [adding] [] `shouldBe` Right False
        carries [] [smuggled Viewer] `shouldBe` Right False
        carries [] [] `shouldBe` Right True

    it "FR-MEM-003 復旧の鍵を使う記録は、何を行う記録でも、次の鍵を一つだけ登録する" do
        let
            (r, _) = roster founded
            code = Map.singleton 1 (permissionsOf RecoveryKey)
            next = EnrollingSuccessor (permissionsOf RecoveryKey)
            bob = mkId 12
            registering =
                [ ActorEvent (ActorRegistered bob "bob" Person.Member)
                , ActorEvent
                    (CredentialAdded bob (NewCredential (assured (Person.mkCredentialId "bob")) testPublicKey "phone"))
                ]
            enrolments =
                [ Enrolling (permissionsOf (Person bob Person.Member)) Nothing False
                , Enrolling (permissionsOf (Passkey bob)) Nothing True
                ]
        for_ [0, 1, 2] \times ->
            carriesExactly r code registering (replicate times next <> enrolments) `shouldBe` Right (times == 1)

    it "招待・サインイン・パスキーの作り直しは、その主体を始め、使い終えたら止める" do
        let
            alice = mkId 11
            after' held event = applied held (either (error . show) id (requiredBy (fst held) event))
            secret = assured (Person.mkInvitationSecret key32)
            inviting =
                ActorEvent
                    (ActorInvited (mkId 60) (ExistingActor alice) (Person.hashInvitationSecret secret) checkedNow)
            terms = Person.SessionTerms (mkId 70) alice (mkId 91) (mkId 1) checkedNow checkedNow genesisEpoch
            evidence = Person.PasskeyEvidence aliceKey "" "" ""
            aliceKey = assured (Person.mkCredentialId "alice")
            changes held event = map snd <$> requiredBy (fst held) event
            invited = after' (roster founded) inviting
            signedIn = after' (roster founded) (ActorEvent (ActorSignedIn (Person.SessionStart terms evidence)))
        Map.lookup 5 (holding (fst invited)) `shouldBe` Just (permissionsOf (Invitation alice))
        changes invited (ActorEvent (ActorJoined (mkId 60) secret)) `shouldBe` Right [Revoking 5]
        Map.lookup 5 (holding (fst signedIn)) `shouldBe` Just (permissionsOf (Session alice (mkId 1)))
        changes signedIn (ActorEvent (ActorSignedOut (mkId 70))) `shouldBe` Right [Revoking 5]
        changes (roster founded) (ActorEvent (ActorCredentialsReset alice [aliceKey]))
            `shouldBe` Right [Revoking 4]

    it "AU9 招く利用者を、招待する側が登録していなければ、招待を操作に直せない" do
        let
            (r, _) = roster founded
            inviting target =
                ActorEvent
                    ( ActorInvited
                        (mkId 60)
                        target
                        (Person.hashInvitationSecret (assured (Person.mkInvitationSecret key32)))
                        checkedNow
                    )
        void' (requiredBy r (inviting (NewActor "carol" Person.Member)))
            `shouldBe` Left (InvitesNobody (mkId 60))
        map snd <$> requiredBy r (inviting (ExistingActor (mkId 11)))
            `shouldBe` Right [Enrolling (permissionsOf (Invitation (mkId 11))) Nothing True]
    where
        void' = fmap (const ())
        uses =
            Map.fromList
                [ (0, permissionsOf (Device (mkId 1) Owner))
                , (3, permissionsOf (Person (mkId 11) Person.Owner))
                , (4, permissionsOf (Passkey (mkId 11)))
                ]
