-- | 署名と暗号化の例（DR-041・DR-050・DR-051）のテスト。
module Infrastructure.Format.CryptoSpec (spec) where

import Control.Monad (when)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import System.Directory (doesFileExist)
import Test.Hspec

import Crypto.PubKey.Curve25519 qualified as X25519
import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (TxHeader (..))
import Domain.Shared.Digest (TxDigest, digestHex, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec
import Infrastructure.Codec.Redactable
import Infrastructure.Crypto
import Infrastructure.Crypto.KeyStore
import Infrastructure.Crypto.Recovery
import Infrastructure.Format.Fixture
import Infrastructure.Store.KeyEnvelope
import Infrastructure.Store.Manifest
import Infrastructure.Store.MergeAttestation
import Support.Fixtures (expectJust, expectRight)
import Support.JsonMutation (fieldMutations)
import Support.Store (memoryKeyStore)


spec :: Spec
spec = do
    describe "DR-041 DR-050 DR-051 署名と暗号化の例" $ beforeAll prepareVectors do
        it "opens the signed transaction, its values and its digest" \_ -> do
            v <- vectors
            (sealed, body) <- openVector v "tx"
            sealedCount sealed `shouldSatisfy` (> 0)
            digestHex (sha256 (LBS.toStrict (canonicalJson (signedBody sealed))) :: TxDigest)
                `shouldBeText` textAt "tx.txDigest" v
            decoded <- expectRight "the transaction" (decodeTxBody body)
            bodyEvents decoded `shouldSatisfy` (not . null)
        it "opens the merge, which carries no signature, and the attestation that names its digest" \_ -> do
            v <- vectors
            (_, body) <- openVector v "mergeTx"
            (_, attested) <- openVector v "attestation"
            merge <- expectRight "the merge" (decodeTxBody body)
            attestation <- expectRight "the attestation" (decodeMergeAttestation attested)
            attestedMerge attestation `shouldBe` txId (bodyHeader merge)
            digestHex (attestedDigest attestation) `shouldBeText` textAt "mergeTx.txDigest" v
        it "opens the manifest and derives its hash" \_ -> do
            v <- vectors
            (_, body) <- openVector v "manifest"
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            manifest <- expectRight "the manifest" (decodeManifest (Id repository) body)
            digestHex (hashOf (Id repository) manifest) `shouldBeText` textAt "manifest.manifestHash" v
        it "signs the same body to the same bytes" \_ -> do
            v <- vectors
            CryptoPassed secret <- Ed.secretKey <$> (textAt "signingSeed" v >>= unhex @ByteString)
            hex (Ed.toPublic secret) `shouldBeText` textAt "signingPublic" v
            wrapped <- textAt "keyEnvelope.object" v
            keyEnvelope <-
                expectRight "the key envelope" (eitherDecodeStrict (TE.encodeUtf8 wrapped) >>= decodeKeyEnvelope)
            signBody secret "KeyEnvelope" (envelopeBody keyEnvelope)
                `shouldBe` Right (envelopeSignature keyEnvelope)
        it "NFR-SEC-010 unwraps the distributed key with the recipient's private key" \_ -> do
            v <- vectors
            wrapped <- textAt "keyEnvelope.object" v
            e <-
                expectRight "the key envelope" (eitherDecodeStrict (TE.encodeUtf8 wrapped) >>= decodeKeyEnvelope)
            CryptoPassed private <-
                X25519.secretKey <$> (textAt "keyEnvelope.recipientPrivate" v >>= unhex @ByteString)
            let
                Id recipient = envelopeRecipient e
                target = WrapTarget (envelopeRepository e) (envelopePurpose e) (envelopeVersion e) recipient
            unwrapped <- expectRight "the key" (unwrapKey private target (envelopeWrapped e))
            hex unwrapped `shouldBeText` textAt "keyEnvelope.unwrapped" v
        it "9.8.5 opens the recovery package with the recovery code" \_ -> do
            v <- vectors
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            code <-
                expectRight "the code" . readRecoveryCode . TE.encodeUtf8 =<< textAt "recoveryPackage.code" v
            package <- textAt "recoveryPackage.package" v >>= unhex
            keys <- memoryKeyStore
            recoverKeys keys repository (uuidOf 30) code package `shouldReturn` Right ()
            for_ [(RootKey, "root"), (DataKey 1, "dek"), (EvidenceKey 1, "eek")] \(slot, name) -> do
                key <-
                    readKey keys repository (uuidOf 30) slot >>= either (fail . show) (expectJust "the recovered key")
                hex key `shouldBeText` textAt ("recoveryPackage." <> name) v
        it "DR-043 rejects an unknown or missing field in every object" \_ -> do
            v <- vectors
            repository <- expectJust "the repository" . UUID.fromText =<< textAt "repository" v
            wrapped <-
                textAt "keyEnvelope.object" v
                    >>= expectRight "the key envelope" . eitherDecodeStrict . TE.encodeUtf8
            manifest <- snd <$> openVector v "manifest"
            attestation <- snd <$> openVector v "attestation"
            let
                accepted decode value = [place | (place, changed) <- fieldMutations value, Right _ <- [decode changed]]
            length (fieldMutations manifest) `shouldSatisfy` (> 10)
            accepted (fmap (const ()) . decodeManifest (Id repository)) manifest `shouldBe` []
            accepted (fmap (const ()) . decodeMergeAttestation) attestation `shouldBe` []
            accepted (fmap (const ()) . decodeKeyEnvelope) wrapped `shouldBe` []
    where
        prepareVectors = do
            update <- writing
            exists <- doesFileExist vectorsPath
            when (update && not exists) (newVectors >>= LBS.writeFile vectorsPath . pretty)
        pretty = (<> "\n") . canonicalJson
