-- | 誰として書いた記録か、どこまで確かめられているか（eyrie の設計書 8.11、AU6）。
module Domain.Authority.SpeakerSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Actor.Approval (ActorClaim (..), ClaimStrength (..), claimStrength)
import Domain.Actor.Registry (PasskeyEvidence (..))
import Domain.Authority
import Domain.Authority.Speaker
import Domain.Membership (MemberRole (..))
import Domain.Shared.Actor (Actor (..))
import Support.Fixtures
import Support.Personnel

import Domain.Actor.Registry qualified as Person


spec :: Spec
spec = describe "誰として書いたか" do
    let
        holding subjects = Map.fromList (zip [0 :: Int ..] (map permissionsOf subjects))
        member p = Person p Person.Member
        onLaptop = Device laptop Bookkeeper
        session p = Session p laptop (mkId 80)
        levels =
            [ ("端末だけ", [onLaptop], RegisteredClaim)
            , ("本人確認のない利用者の権限", [onLaptop, member bob], RegisteredClaim)
            , ("サインイン", [onLaptop, member bob, session bob], SignedInClaim)
            , ("ほかの端末のサインイン", [Device phone Bookkeeper, member bob, session bob], RegisteredClaim)
            , ("ほかの人のサインイン", [onLaptop, member bob, session alice], RegisteredClaim)
            , ("パスキー", [onLaptop, member bob, Passkey bob bobKey], ApprovedClaim)
            , ("ほかの人のパスキー", [onLaptop, member bob, member alice, Passkey alice aliceKey], RegisteredClaim)
            , ("利用者の権限のない、パスキーだけ", [onLaptop, Passkey bob bobKey], RegisteredClaim)
            , ("サインインとパスキー", [onLaptop, member bob, session bob, Passkey bob bobKey], ApprovedClaim)
            ]

    describe "AU6 段は、使った権限から決まる" $
        for_ levels \(what, subjects, expected) ->
            it what do
                strengthOf (holding subjects) (RegisteredAs bob) `shouldBe` expected
                claimStrength (claimOf (holding subjects) (RegisteredAs bob)) `shouldBe` expected
                -- 登録していない名前は、何を使っても名乗りのまま
                strengthOf (holding subjects) (SaidToBe "bob") `shouldBe` DeclaredClaim

    it "権限を使われた利用者は、パスキーだけ・サインインだけでも数える" do
        spokenFor (holding [onLaptop]) `shouldBe` mempty
        spokenFor (holding [onLaptop, member bob]) `shouldBe` Set.fromList [bob]
        spokenFor (holding [onLaptop, Passkey alice aliceKey, session bob])
            `shouldBe` Set.fromList [alice, bob]

    it "主体から段を除く。システムと規則は、人ではない" do
        map
            (speakerOf . User)
            [ Declared "bob"
            , Registered bob
            , SignedIn bob (mkId 80)
            , Approved bob (PasskeyEvidence bobKey "" "" "")
            ]
            `shouldBe` [Just (SaidToBe "bob"), Just (RegisteredAs bob), Just (RegisteredAs bob), Just (RegisteredAs bob)]
        map speakerOf [System "owl-merge/1", Rule "r" 1] `shouldBe` [Nothing, Nothing]
