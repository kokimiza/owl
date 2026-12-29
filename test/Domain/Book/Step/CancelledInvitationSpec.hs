-- | 復旧と端末の失効で、前に出した招待を使えなくする（eyrie の設計書 11.9）。
module Domain.Book.Step.CancelledInvitationSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Clock (addUTCTime)
import Test.Hspec

import Domain.Actor.Registry (ActorError (..), ActorEvent (..), ActorId)
import Domain.Authority
import Domain.Authority.Carried
import Domain.Book
import Domain.Book.Step
import Domain.Event
import Domain.Membership
    ( MemberRole (Bookkeeper)
    , MembershipError (..)
    , MembershipEvent (..)
    , PeerId
    )
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Personnel

import Domain.Actor.Registry qualified as Person
import Domain.Membership qualified as Membership


spec :: Spec
spec = describe "前に出した招待と、復旧コード" do
    created <- runIO bookCreated
    let
        settled = settledBook created
        base = [0 .. 3]
        above history (n, who, events) = history <> [written history n (map number history) who events]
        building = foldl' above settled
        try history who events = do
            judged <- either (fail . show) pure (putAll history nothingJudged history)
            pure (() <$ put history judged (written history 30 (map number history) who events))
        tablet, spare :: PeerId
        tablet = mkId 4
        spare = mkId 5
        withCode = [(Enrolled person 0, RecoveryKey)]
        recovery =
            [ MembershipEvent
                ( OwnerRecovered
                    spare
                    (signing 5)
                    (exchange 5)
                    (assured (Membership.mkOrganizationRootKey (bytes 102)))
                    ""
                )
            , rotated
            ]
        -- その記録で登録した端末
        enrolledBy n d role history =
            case [ Enrolled n at
                 | r <- history
                 , number r == n
                 , (at, Carried (Enrolling permissions _ _) _) <- zip [0 ..] (carries r)
                 , permissions == permissionsOf (Device d role)
                 ] of
                p : _ -> (p, Device d role)
                [] -> error "fixture: not enrolled"
        invitedFrom d n =
            MembershipEvent
                ( PeerInvited
                    (mkId n)
                    d
                    (addUTCTime 3600 checkedNow)
                    (Membership.hashInvitationSecret (assured (Membership.mkInvitationSecret (bytes 1))))
                )
        cancelled n = Left (NotAllowed [BookMembershipError (InviteInvalidatedError (mkId n))])
        revokes r = [p | Carried (Revoking p) _ <- carries r]

    describe "復旧" do
        it "FR-MEM-003 復旧の後は、前の端末の招待で参加できない" do
            let
                recovered = building [(10, withCode, recovery)]
                newOwner = [enrolledBy 10 spare Membership.Owner recovered, asAlice, aliceSigns]
            try settled approved [adding 51 (mkId 6) 6 Bookkeeper] `shouldReturn` Right ()
            try recovered newOwner [adding 51 (mkId 6) 6 Bookkeeper] `shouldReturn` cancelled 51

        it "FR-MEM-003 復旧の後に出した招待では、参加できる" do
            let
                recovered = building [(10, withCode, recovery)]
                newOwner = [enrolledBy 10 spare Membership.Owner recovered, asAlice, aliceSigns]
                invited = above recovered (11, newOwner, [invitedFrom spare 52])
            try invited newOwner [adding 52 (mkId 6) 6 Bookkeeper] `shouldReturn` Right ()

        it "FR-MEM-003 未使用の利用者の招待を、復旧の記録がすべて止める" do
            let
                invited = building [(10, approved, [welcoming 70 bob, welcoming 71 bob])]
                r = written invited 11 (10 : base) withCode recovery
            [Enrolled 10 0, Enrolled 10 1] `shouldSatisfy` all (`elem` revokes r)
            try invited withCode recovery `shouldReturn` Right ()

    describe "端末の失効" do
        let
            history =
                building
                    [ (10, approved, [adding 51 tablet 4 Membership.Owner, invite 53, welcoming 71 bob])
                    , (11, onTablet, [invitedFrom tablet 52, welcoming 70 bob])
                    ]
            onTablet = [(Enrolled 10 0, Device tablet Membership.Owner), asAlice, aliceSigns]
            revoking = [MembershipEvent (PeerRevoked tablet why Nothing), rotated]
            after' = above history (12, approved, revoking)
        it "FR-MEM-004 失効した端末が出した招待では、参加できない。ほかの端末の招待は残る" do
            try history approved [adding 52 (mkId 6) 6 Bookkeeper] `shouldReturn` Right ()
            try after' approved [adding 52 (mkId 6) 6 Bookkeeper] `shouldReturn` cancelled 52
            try after' approved [adding 53 (mkId 6) 6 Bookkeeper] `shouldReturn` Right ()

        it "FR-MEM-004 同じ名前の端末を登録し直しても、前の招待は生き返らない" do
            let
                again = above after' (13, approved, [adding 53 tablet 7 Membership.Owner])
            try again approved [adding 52 (mkId 6) 6 Bookkeeper] `shouldReturn` cancelled 52

        it "FR-MEM-004 失効の記録が、その端末で出した利用者の招待だけを止める" do
            let
                r = written history 12 (map number history) approved revoking
            revokes r `shouldBe` [Enrolled 10 0, Enrolled 11 0]

    describe "復旧コードでのパスキーの追加" do
        let
            refused = Left (NotAllowed [BookActorError RecoveryNotAuthorized])
            dave :: ActorId
            dave = mkId 14
        it "FR-ACT-007 前のパスキーを残したまま足す記録は断る。すべて止めるか、復旧そのものと同じ記録なら足せる" $
            for_
                [ ([addKey alice "new"], refused)
                , ([ActorEvent (ActorCredentialsReset alice [aliceKey]), addKey alice "new"], Right ())
                , (recovery <> [addKey alice "new"], Right ())
                ]
                \(events, expected) -> try settled withCode events `shouldReturn` expected

        it "FR-ACT-007 パスキーのない利用者の一つ目と、Owner か本人が承認した追加は、これまでどおり足せる" do
            let
                keyless = building [(10, approved, [ActorEvent (ActorRegistered dave "dave" Person.Member)])]
            try keyless withCode [addKey dave "dave"] `shouldReturn` Right ()
            for_ [asAlice : aliceSigns : withCode, asBob : bobSigns : withCode] \who ->
                try settled who [addKey bob "new"] `shouldReturn` Right ()
