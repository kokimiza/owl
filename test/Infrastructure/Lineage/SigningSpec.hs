-- | 主体の署名の検証（packages/eyrie/docs/design/08-owl.md 8.7）。
module Infrastructure.Lineage.SigningSpec (spec) where

import Crypto.Error (CryptoFailable (..))
import Data.Foldable (for_)
import Eyrie hiding (Proof (..))
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Steady.Ed25519 qualified as Ed

import Domain.Actor.Registry (OrganizationId, mkCredentialId, mkInvitationKey)
import Domain.Authority
import Domain.Authority.Carried (Carried (..))
import Domain.Authority.Key
import Domain.Membership (MemberRole (Owner), mkMemberSigningKey, mkOrganizationRootKey)
import Infrastructure.Lineage.Signing
import Support.Fixtures
import Support.PasskeyFixture


organization :: OrganizationId
organization = mkId 90


secretFrom :: Int -> Ed.SecretKey
secretFrom n = case Ed.secretKey (BS.replicate 32 (fromIntegral n)) of
    CryptoPassed key -> key
    CryptoFailed _ -> error "fixture key"


message, another :: SignedMessage
message = SignedMessage "eyrie/commit-signature/1\0ed25519/1\0sha256/commit/1\0aaaa"
another = SignedMessage "eyrie/commit-signature/1\0ed25519/1\0sha256/commit/1\0aaab"


spec :: Spec
spec = describe "Infrastructure.Lineage.Signing" do
    let
        public n = BA.convert (Ed.toPublic (secretFrom n)) :: BS.ByteString
        enrolling subject =
            Carried (Enrolling (permissionsOf subject) Nothing (proofOf subject))
                :: Maybe VerifyingKey -> Carried ()
        device = enrolling (Device (mkId 1) Owner)
        keyed =
            [ device (DeviceVerifier <$> mkMemberSigningKey (public 1))
            , enrolling (Invitation (mkId 11) (mkId 50)) (InvitationVerifier <$> mkInvitationKey (public 1))
            , Carried
                (EnrollingSuccessor (permissionsOf RecoveryKey))
                (RecoveryVerifier <$> mkOrganizationRootKey (public 1))
            ]
        passkeyOf credential = enrolling (Passkey (mkId 11) credential) (Just (PasskeyVerifier testPublicKey))
        signedBy' signer at = Signature (scheme signer) <$> (sign signer at >>= expectRight "署名")
        answering org key = passkeySigner (fmap Right . answerTo org key)
        checks = checkedAgainst organization

    it "FR-EYR-027 端末・招待・復旧の鍵は、登録に付いた公開鍵で確かめる" do
        good <- signedBy' (keySigner (secretFrom 1)) message
        bad <- signedBy' (keySigner (secretFrom 2)) message
        for_ keyed \one -> do
            checks one message good `shouldBe` Genuine
            checks one another good `shouldBe` Forged
            checks one message bad `shouldBe` Forged
            checks one message good {signatureBytes = BS.drop 1 (signatureBytes good)} `shouldBe` Forged

    it "AU6 パスキーは、この組織あてに、この記録へ答えたものだけを認める" do
        let
            mine = passkeyOf testCredentialId
        good <- signedBy' (answering organization testScalar) message
        checks mine message good `shouldBe` Genuine
        checks mine another good `shouldBe` Forged
        checks (passkeyOf (assured (mkCredentialId "other"))) message good `shouldBe` Forged
        elsewhere <- signedBy' (answering (mkId 91) testScalar) message
        checks mine message elsewhere `shouldBe` Forged
        stolen <- signedBy' (answering organization otherScalar) message
        checks mine message stolen `shouldBe` Forged

    it "鍵のない主体と、方式の違う署名は、本物にならない" do
        ed <- signedBy' (keySigner (secretFrom 1)) message
        key <- signedBy' (answering organization testScalar) message
        checks (device Nothing) message ed `shouldBe` Forged
        checks (passkeyOf testCredentialId) message ed `shouldBe` Forged
        checks (device (DeviceVerifier <$> mkMemberSigningKey (public 1))) message key `shouldBe` Forged
        checks
            (device (DeviceVerifier <$> mkMemberSigningKey (public 1)))
            message
            ed {signatureScheme = "webauthn-es256/1"}
            `shouldBe` Forged
        checks (passkeyOf testCredentialId) message key {signatureScheme = "ed25519/1"} `shouldBe` Forged

    it "FR-EYR-028 知らない方式は、偽物とは言わない" $
        checks
            (device (DeviceVerifier <$> mkMemberSigningKey (public 1)))
            message
            (Signature "ml-dsa/1" "x")
            `shouldBe` UnknownScheme
