-- | 解決と裏書きの権限（eyrie の設計書 11.3）。
module Domain.Authority.EndorsementSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Registry (ActorId, CredentialId)
import Domain.Authority
import Domain.Authority.Endorsement
import Domain.Membership (MemberRole (..), PeerId)
import Support.Fixtures (assured, mkId)

import Domain.Actor.Registry qualified as Person


phone, laptop, tablet :: PeerId
phone = mkId 1
laptop = mkId 2
tablet = mkId 3


alice, bob :: ActorId
alice = mkId 11
bob = mkId 12


aliceKey, bobKey :: CredentialId
aliceKey = assured (Person.mkCredentialId "alice")
bobKey = assured (Person.mkCredentialId "bob")


-- | 挙げた主体の、すべての権限を使う。
using :: [Subject] -> Uses Int
using = Map.fromList . zip [1 ..] . map permissionsOf


owner, bookkeeper, viewer :: Subject
owner = Device phone Owner
bookkeeper = Device laptop Bookkeeper
viewer = Device tablet Viewer


byAlice, byBob :: [Subject]
byAlice = [Person alice Person.Owner, Passkey alice aliceKey]
byBob = [Person bob Person.Member, Passkey bob bobKey]


spec :: Spec
spec = describe "解決と裏書きの権限" do
    describe "FR-ACT-005 分岐の解決" do
        it "Member 以上がパスキーで承認すれば、記帳係の端末からでもできる" $
            map (mayResolve . using) [bookkeeper : byBob, bookkeeper : byAlice, owner : byBob]
                `shouldBe` [True, True, True]
        it "承認がなければ、管理する端末が、許しを使ったときだけできる" $
            map (mayResolve . using) [[owner, Waiver], [owner], [bookkeeper, Waiver], [bookkeeper]]
                `shouldBe` [True, False, False, False]
        it "サインインや、名乗っただけの利用者、別の利用者のパスキーでは、承認にならない" $
            map
                (mayResolve . using)
                [ [bookkeeper, Person bob Person.Member, Session bob laptop (mkId 70)]
                , [bookkeeper, Person bob Person.Member]
                , [bookkeeper, Person bob Person.Member, Passkey alice aliceKey]
                ]
                `shouldBe` [False, False, False]
        it "閲覧だけの端末からは、承認があってもできない" $
            map (mayResolve . using) [viewer : byAlice, [viewer, Waiver]] `shouldBe` [False, False]

    describe "FR-MEM-003 裏書き" do
        it "ふつうの記録は、書く権限か復旧の鍵を使った記録が裏書きする" $
            map (mayEndorse . using) [[owner], [bookkeeper], [RecoveryKey], [viewer], viewer : byAlice]
                `shouldBe` [True, True, True, False, False]
        it "登録は、Owner の端末が Owner のパスキーの承認を付けた記録か、復旧の鍵を使った記録だけが裏書きする" $
            map
                (mayEndorseEnrolment . using)
                [ owner : byAlice
                , [RecoveryKey]
                , [owner]
                , [owner, Waiver]
                , owner : byBob
                , bookkeeper : byAlice
                , [owner, Person alice Person.Owner, Session alice phone (mkId 70)]
                ]
                `shouldBe` [True, True, False, False, False, False, False]
        it "サインインのほかの、すべての登録に、重い裏書きが要る" do
            let
                enrolling s = Enrolling (permissionsOf s) Nothing (proofOf s) :: Change Int
            map
                (needsOwnerToEndorse . enrolling)
                ([owner, Waiver, Invitation bob (mkId 60)] <> byAlice)
                `shouldBe` [True, True, True, True, True]
            needsOwnerToEndorse (EnrollingSuccessor (permissionsOf RecoveryKey) :: Change Int) `shouldBe` True
            needsOwnerToEndorse (enrolling (Session bob laptop (mkId 70))) `shouldBe` False
            map needsOwnerToEndorse [Revoking (1 :: Int), Withdrawing 1 (Set.singleton Manage)]
                `shouldBe` [False, False]
