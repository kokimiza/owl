-- | 検証の証明のキャッシュ（設計書 9.13.1）：この端末の鍵で認証できないもの・形の合わないものは使わない。
module Infrastructure.Store.AttestationCacheSpec (spec) where

import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.UUID.Types (UUID)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Digest (ObjectHash, digestHex, sha256)
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.AttestationCache
import Paths_owl (version)
import Support.TempDir (withTempDir)

import Infrastructure.Crypto qualified as Crypto


key :: ScrubbedBytes
key = BA.convert (BS.replicate 32 7)


firstId, secondId :: UUID
firstId = UUID.fromWords 1 2 3 4
secondId = UUID.fromWords 5 6 7 8


attestations :: Map UUID Attestation
attestations =
    Map.fromList [(firstId, Attestation (sha256 "one")), (secondId, Attestation (sha256 "two"))]


-- | 一件の正しい並び（ID とハッシュの 16 進）。
rowFor :: UUID -> ByteString -> ByteString
rowFor objectId file = LBS.toStrict (UUID.toByteString objectId) <> T.encodeUtf8 (digestHex hash)
    where
        hash = sha256 file :: ObjectHash


-- | 平文と版を選んだキャッシュのファイルを直接置く。
placed :: FilePath -> ByteString -> ByteString -> IO ()
placed root aad plain =
    Crypto.seal key aad plain >>= \case
        Left e -> expectationFailure e
        Right (nonce, cipher) -> do
            createDirectoryIfMissing True (takeDirectory (attestationCachePath root))
            BS.writeFile (attestationCachePath root) (nonce <> cipher)


current :: ByteString
current = "owl/attestation-cache/1/" <> BC.pack (showVersion version)


spec :: Spec
spec = describe "Infrastructure.Store.AttestationCache" $ do
    describe "NFR-SEC-008 9.13.1 読み書き" $ do
        it "NFR-SEC-008 reads back what it wrote, and nothing at all for an empty one" $
            withTempDir \root -> do
                saveAttestations key root attestations
                loadAttestations key root `shouldReturn` attestations
                saveAttestations key root Map.empty
                loadAttestations key root `shouldReturn` Map.empty
        it "has nothing when there is no file" $
            withTempDir \root -> loadAttestations key root `shouldReturn` Map.empty
        it "uses a cache of the current format and OWL version (completeness of the checks below)" $
            withTempDir \root -> do
                placed root current (rowFor firstId "one" <> rowFor secondId "two")
                loadAttestations key root `shouldReturn` attestations

    describe "9.13.1 使えないキャッシュは捨てる" $ do
        it "discards a cache of another format or written by another OWL version" $
            withTempDir \root -> do
                placed root ("owl/attestation-cache/0/" <> BC.pack (showVersion version)) (rowFor firstId "one")
                loadAttestations key root `shouldReturn` Map.empty
                placed root "owl/attestation-cache/1/0.0.0-other" (rowFor firstId "one")
                loadAttestations key root `shouldReturn` Map.empty
        it "discards the whole cache when one row is malformed or cut short, instead of dropping that row" $
            withTempDir \root -> do
                placed root current (rowFor firstId "one" <> BS.take 79 (rowFor secondId "two"))
                loadAttestations key root `shouldReturn` Map.empty
                placed
                    root
                    current
                    (rowFor firstId "one" <> BS.take 16 (rowFor secondId "two") <> BC.replicate 64 'z')
                loadAttestations key root `shouldReturn` Map.empty
                -- UTF-8 として読めないハッシュ
                placed
                    root
                    current
                    (rowFor firstId "one" <> BS.take 16 (rowFor secondId "two") <> BS.replicate 64 0xFF)
                loadAttestations key root `shouldReturn` Map.empty
        it "discards a cache that lists the same object twice (no silent choice between them)" $
            withTempDir \root -> do
                placed root current (rowFor firstId "one" <> rowFor firstId "two")
                loadAttestations key root `shouldReturn` Map.empty
        it "NFR-SEC-008 discards a cache whose ciphertext is damaged or sealed with another key" $
            withTempDir \root -> do
                saveAttestations key root attestations
                bytes <- BS.readFile (attestationCachePath root)
                BS.writeFile (attestationCachePath root) (BS.take 30 bytes <> BS.map (+ 1) (BS.drop 30 bytes))
                loadAttestations key root `shouldReturn` Map.empty
                saveAttestations (BA.convert (BS.replicate 32 8)) root attestations
                loadAttestations key root `shouldReturn` Map.empty
                BS.writeFile (attestationCachePath root) "short"
                loadAttestations key root `shouldReturn` Map.empty

    describe "9.13.1 書けなくても帳簿の処理を止めない" $ do
        it "returns without an exception and leaves no temporary file when the cache cannot be replaced" $
            withTempDir \root -> do
                -- 置き換え先がフォルダなので、名前の変更が失敗する
                createDirectoryIfMissing True (attestationCachePath root)
                saveAttestations key root attestations
                doesDirectoryExist (attestationCachePath root) `shouldReturn` True
                listDirectory (takeDirectory (attestationCachePath root)) `shouldReturn` ["attestations.bin"]
        it "returns without an exception when the cache folder cannot be made" $
            withTempDir \root -> do
                createDirectoryIfMissing True (takeDirectory (takeDirectory (attestationCachePath root)))
                BS.writeFile (takeDirectory (attestationCachePath root)) "a file where the folder should be"
                saveAttestations key root attestations
                loadAttestations key root `shouldReturn` Map.empty
