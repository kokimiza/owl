-- | 一つの記録に並べて書くものの文書（packages/eyrie/docs/design/08-owl.md 8.10）。
module Infrastructure.Lineage.SpokenSpec (spec) where

import Data.Aeson (eitherDecodeStrict)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Eyrie hiding (Enrollee (..), Proof (..))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Set qualified as Set
import Eyrie qualified

import Domain.Authority
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key
import Domain.Book.Step.Standpoint (Enrolled (..))
import Domain.Membership (MemberRole (..), mkOrganizationRootKey)
import Infrastructure.Codec
import Infrastructure.Codec.Compact (decodeCompact, encodeCompact)
import Infrastructure.Codec.Document (typedAs)
import Infrastructure.Format.Fixture (bodyWithEvent, eventsPath, fileLines)
import Infrastructure.Lineage.Spoken
import Support.Fixtures
import Support.PasskeyFixture (testCredentialId, testPublicKey)
import Support.Personnel (bytes, signing)


earlier :: CommitId
earlier = assured (commitId (DigestName "sha256/commit/1") (BS.replicate 32 7))


who :: Int -> Who
who = Enrolled earlier


operations :: [Carried Who]
operations =
    [ Carried
        (Enrolling (permissionsOf (Device (mkId 1) Owner)) Nothing SignsWhenUsed)
        (Just (DeviceVerifier (signing 1)))
    , Carried
        (Enrolling (permissionsOf (Device (mkId 1) Bookkeeper)) (Just (who 0)) SignsWhenUsed)
        (Just (DeviceVerifier (signing 1)))
    , Carried
        (Enrolling (permissionsOf (Passkey (mkId 11) testCredentialId)) Nothing SignsFromEnrolment)
        (Just (PasskeyVerifier testPublicKey))
    , Carried (Enrolling (permissionsOf Waiver) Nothing Keyless) Nothing
    , Carried
        (EnrollingSuccessor (permissionsOf RecoveryKey))
        (RecoveryVerifier <$> mkOrganizationRootKey (bytes 9))
    , Carried (Revoking (who 3)) Nothing
    , Carried (Withdrawing (who 0) (Set.fromList [Write, Manage])) Nothing
    , Carried
        ( HandingKey
            (assured (mkRecordKeyName (BS.replicate 16 5)))
            (Set.fromList [Already (who 0), EnrolledAlong 2])
        )
        Nothing
    ]


spec :: Spec
spec = describe "Infrastructure.Lineage.Spoken" do
    events <- runIO do
        published <- fileLines eventsPath
        foldMap bodyEvents
            <$> traverse
                (\line -> expectRight "見本のイベント" (eitherDecodeStrict line >>= bodyWithEvent >>= decodeTxBody))
                published
    let
        erasure = Erasing (ValueRef earlier 0 :| [ValueRef earlier 4])
        -- 規則に渡す形。抹消できる値は、参照に替わる
        referred = fmap (const (ValueRef earlier 0))
        again one = toSpoken one >>= fromSpoken . referred

    it "FR-EYR-020 権限の操作と抹消の宣言は、書いて読むと元に戻る" $
        for_ (erasure : map Carrying operations) \one -> again one `shouldBe` Right one

    it "帳簿のイベントは、どの種類も、イベントとして読める" do
        length events `shouldSatisfy` (> 150)
        for_ events \event -> case again (Stated event) of
            Right (Stated _) -> pure ()
            other -> expectationFailure (show other)

    it "写しに使う形でも、どの種類も元に戻る" $
        for_ (erasure : map Carrying operations <> map Stated events) \one ->
            decodeCompact (encodeCompact one) `shouldBe` Just one

    it "FR-EYR-020 操作だけが、同じ意味の支配イベントになる" do
        let
            granted permissions key = Set.insert (VerifiedBy key) (Set.map May permissions)
            old = Principal earlier 0
        map (controlIn . Carrying) operations
            `shouldBe` map
                Just
                [ Enrol
                    ( Enrolment
                        (granted (permissionsOf (Device (mkId 1) Owner)) (DeviceVerifier (signing 1)))
                        Nothing
                        Eyrie.ItsSignature
                    )
                , Enrol
                    ( Enrolment
                        (granted (permissionsOf (Device (mkId 1) Bookkeeper)) (DeviceVerifier (signing 1)))
                        (Just old)
                        Eyrie.ItsSignature
                    )
                , Enrol
                    ( Enrolment
                        (granted (permissionsOf (Passkey (mkId 11) testCredentialId)) (PasskeyVerifier testPublicKey))
                        Nothing
                        Eyrie.ItsSignatureThroughout
                    )
                , Enrol (Enrolment (Set.singleton (May Unattended)) Nothing Eyrie.NoProof)
                , EnrolForOneUse
                    (granted (permissionsOf RecoveryKey) (RecoveryVerifier (assured (mkOrganizationRootKey (bytes 9)))))
                , Revoke (Principal earlier 3)
                , Withdraw old (Set.fromList [May Write, May Manage])
                , Entrust
                    (assured (keyName (BS.replicate 16 5)))
                    (Set.fromList [Eyrie.Enrolled old, Eyrie.EnrolledHere 2])
                ]
        for_ (erasure : map Stated events) \one -> controlIn one `shouldBe` Nothing

    it "消す値を指すのは、抹消の宣言だけ" do
        erasedBy erasure `shouldBe` Set.fromList [ValueRef earlier 0, ValueRef earlier 4]
        for_ (map Carrying operations <> map Stated events) \one -> erasedBy one `shouldBe` Set.empty

    it "鍵を除けば、登録した権限だけが残る" $
        for_ operations \one -> case (controlIn (Carrying one), change one) of
            (Just (Enrol e), Enrolling permissions _ _) -> do
                permitted (grants e) `shouldBe` permissions
                keyIn (grants e) `shouldBe` verifiedBy one
            _ -> pure ()

    it "空の宣言、参照でないもの、操作に紛れた抹消できる値、別の版を、読まない" do
        let
            refused = fromSpoken :: Typed ValueRef -> Either String Spoken
            named kind contents = assured (either (const Nothing) Just (typedAs kind contents))
        for_
            [ named "Erasure" (List [])
            , named "Erasure" Null
            , named "Erasure" (List [Written "x"])
            , named "Authority" Null
            , named "Authority" (Redactable (ValueRef earlier 0))
            , (named "Erasure" (List [valueRefDocument (ValueRef earlier 0)])) {typeVersion = assured (int53 99)}
            , named "Unknown" Null
            ]
            \document -> (document, refused document) `shouldSatisfy` (isLeft . snd)
