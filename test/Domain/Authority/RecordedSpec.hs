-- | 記録のイベントから求めた権限の操作が、OWL の今の登録簿と同じ結果になること（eyrie の設計書 8.11）。
module Domain.Authority.RecordedSpec (spec) where

import Control.Monad (guard)
import Data.Foldable (for_)
import Data.Function (on)
import Data.List (groupBy, sortOn)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Invitation
import Domain.Actor.Registry
    ( ActorEvent (..)
    , ActorId
    , ActorRegistry
    , ApprovalPolicy (..)
    , CredentialId
    , NewCredential (..)
    )
import Domain.Authority
import Domain.Authority.Carried
import Domain.Authority.Key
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


type Held = (Basis Int, Int)


blank :: Basis Int
blank = Basis (Standing Map.empty Map.empty) Map.empty Map.empty Nothing Map.empty Map.empty Map.empty


-- | 求めた操作を、そのまま当てる。
applied :: Held -> [Demand Int] -> Held
applied = foldl' \(now, n) demand -> case demand of
    Exactly (Carried change key) -> case change of
        Enrolling permissions _ _ -> (enrol n permissions key now, n + 1)
        EnrollingSuccessor permissions -> (enrol n permissions key now, n + 1)
        Revoking p -> (onActive (Map.delete p) now, n)
        Withdrawing p taken -> (onActive (Map.adjust (`Set.difference` taken) p) now, n)
        HandingKey _ _ -> (now, n)
    _ -> (now, n)
    where
        onActive f now = now {standing = (standing now) {active = f (active (standing now))}}
        enrol n permissions key now =
            now {
                standing =
                    Standing
                        (Map.insert n permissions (active (standing now)))
                        (Map.insert n permissions (enrolled (standing now)))
                , verifiers = maybe id (Map.insert n) key (verifiers now)
                }


plain :: Change p -> Demand p
plain change = Exactly (Carried change Nothing)


verified :: Change p -> VerifyingKey -> Demand p
verified change = Exactly . Carried change . Just


data Book = Book {
    members :: MembershipState
    , registry :: ActorRegistry
    , roster :: Held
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
        (Book emptyMembership (Person.emptyRegistry (mkId 90)) (blank, 0))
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
        next = b {roster = applied (roster b) required}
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
            <> [MembershipEvent (PeerRevoked d why Nothing) | d <- others, Just _ <- [roleOf d]]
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
subjectsIn (now, _) =
    Set.fromList
        [ Set.unions (map snd valid)
        | valid <- groupBy ((==) `on` fst) (sortOn fst named)
        , any (notASession . fst) valid
        ]
    where
        named =
            [ (name, permissions)
            | permissions <- Map.elems (active (standing now))
            , Just name <- [subjectOf permissions >>= nameOf]
            ]
        notASession = \case
            SessionName _ -> False
            _ -> True


expected :: Book -> Set (Set Permission)
expected b =
    Set.fromList
        $ map permissionsOf
        $ [Device d (memberRole m) | d <- devices, Just m <- [currentMember d (members b)]]
            <> [Person p role | p <- people, Just role <- [personRole b p]]
            <> [Passkey p c | p <- people, c <- keysOf b p]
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
                    [ counterexample (show (event, change)) (mayChange (standing r) uses change)
                    | (b, event, _) <- steps
                    , let
                        (r, _) = roster b
                    , Right required <- [requiredBy r event]
                    , Exactly (Carried change _) <- required
                    ]

    it "並行して二度登録された端末を失効させると、どちらの登録も止める" do
        let
            twice =
                blank {standing = Standing registered registered, verifiers = DeviceVerifier signing <$ registered}
            registered = Map.fromList [(1 :: Int, device Bookkeeper), (2, device Owner)]
            device = permissionsOf . Device (mkId 2)
        requiredBy twice (MembershipEvent (PeerRevoked (mkId 2) why Nothing))
            `shouldBe` Right [plain (Revoking 2), plain (Revoking 1)]
        requiredBy twice (MembershipEvent (PeerRoleChanged (mkId 2) Viewer))
            `shouldBe` Right
                [ plain (Withdrawing 2 (Set.fromList [Write, Manage]))
                , plain (Withdrawing 1 (Set.singleton Write))
                ]

    it "もう有効でない主体を止める記録や変える記録は、操作に直せない" do
        let
            (r, _) = roster founded
        for_
            [ (MembershipEvent (PeerRevoked (mkId 2) why Nothing), DeviceName (mkId 2))
            , (MembershipEvent (PeerRoleChanged (mkId 2) Owner), DeviceName (mkId 2))
            , (ActorEvent (ActorRetired (mkId 12) why), PersonName (mkId 12))
            , (ActorEvent (ActorSignedOut (mkId 70)), SessionName (mkId 70))
            ]
            \(event, name) -> (() <$ requiredBy r event) `shouldBe` Left (NotStanding name)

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
        requiredBy
            r
            ( MembershipEvent
                ( OwnerRecovered
                    (mkId 3)
                    signing
                    exchange
                    (assured (Membership.mkOrganizationRootKey (BS.replicate 32 9)))
                    "signature"
                )
            )
            `shouldBe` Right
                [ plain (Revoking 0)
                , plain (Revoking 5)
                , verified
                    (Enrolling (permissionsOf (Device (mkId 3) Owner)) Nothing SignsWhenUsed)
                    (DeviceVerifier signing)
                ]

    it "招待・サインイン・パスキーの作り直しは、その主体を始め、使い終えたら止める" do
        let
            alice = mkId 11
            after' held event = applied held (either (error . show) id (requiredBy (fst held) event))
            secret = assured (mkInvitationSecret key32)
            signature = signJoining secret (mkId 90) (mkId 60) alice (NewCredential aliceKey testPublicKey "phone")
            inviting =
                ActorEvent
                    (ActorInvited (mkId 60) alice (invitationKeyOf secret) checkedNow)
            terms = Person.SessionTerms (mkId 70) alice (mkId 91) (mkId 1) checkedNow checkedNow genesisEpoch
            evidence = Person.PasskeyEvidence aliceKey "" "" ""
            aliceKey = assured (Person.mkCredentialId "alice")
            changes held event = requiredBy (fst held) event
            invited = after' (roster founded) inviting
            signedIn = after' (roster founded) (ActorEvent (ActorSignedIn (Person.SessionStart terms evidence)))
        Map.lookup 5 (active (standing (fst invited)))
            `shouldBe` Just (permissionsOf (Invitation alice (mkId 60)))
        changes invited (ActorEvent (ActorJoined (mkId 60) signature)) `shouldBe` Right [plain (Revoking 5)]
        changes invited (ActorEvent (ActorInvitationWithdrawn (mkId 60) why))
            `shouldBe` Right [plain (Revoking 5)]
        for_ [ActorJoined (mkId 61) signature, ActorInvitationWithdrawn (mkId 61) why] \event ->
            changes invited (ActorEvent event) `shouldBe` Left (NotStanding (InvitationName (mkId 61)))
        Map.lookup 5 (active (standing (fst signedIn)))
            `shouldBe` Just (permissionsOf (Session alice (mkId 1) (mkId 70)))
        changes signedIn (ActorEvent (ActorSignedOut (mkId 70))) `shouldBe` Right [plain (Revoking 5)]
        changes (roster founded) (ActorEvent (ActorCredentialsReset alice [aliceKey]))
            `shouldBe` Right [plain (Revoking 4)]
    where
        uses =
            Map.fromList
                [ (0, permissionsOf (Device (mkId 1) Owner))
                , (3, permissionsOf (Person (mkId 11) Person.Owner))
                , (4, permissionsOf (Passkey (mkId 11) (assured (Person.mkCredentialId "alice"))))
                ]
