-- | 状態キャッシュ（設計書 9.13.1）：形式の版と OWL の版が合わないキャッシュ、読めないキャッシュは使わない。
module Infrastructure.Store.StateCacheSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.ByteArray (ScrubbedBytes)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.UUID.Types qualified as UUID

import Domain.Book (emptyBookState)
import Domain.Shared.Digest (digestHex, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (Stored (..))
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.StateCache
import Paths_owl (version)
import Support.History (History (..), closingHistory)
import Support.TempDir (withTempDir)

import Infrastructure.Crypto qualified as Crypto


key :: ScrubbedBytes
key = BA.convert (BS.replicate 32 7)


cache :: StateCache
cache =
    StateCache {
        cacheTips = Set.empty
        , cacheTxs = Set.empty
        , cacheState = emptyBookState
        , cacheObjects = Map.empty
        }


-- | 正しいキャッシュの各項目（形式の版と OWL の版は現在のもの）。
fields :: [(Aeson.Key, Value)]
fields =
    [ "format" .= (7 :: Int)
    , "owl" .= showVersion version
    , "tips" .= ([] :: [String])
    , "txs" .= ([] :: [String])
    , "state" .= toStored emptyBookState
    , "objects" .= ([] :: [Value])
    ]


-- | 項目を差し替えたキャッシュのファイルを直接置く。
placed :: FilePath -> [(Aeson.Key, Value)] -> IO ()
placed root changes = do
    let
        plain = LBS.toStrict (Aeson.encode (Aeson.Object (KeyMap.fromList changes <> KeyMap.fromList fields)))
    sealed <- Crypto.seal key "owl/state-cache/2" plain
    case sealed of
        Left e -> expectationFailure e
        Right (nonce, cipher) -> do
            createDirectoryIfMissing True (takeDirectory (stateCachePath root))
            BS.writeFile (stateCachePath root) (nonce <> cipher)


txIdText :: String
txIdText = "01a2a0aa-4045-7278-b6e4-83b94db38f99"


-- | 置いたキャッシュのオブジェクト一件（この端末の検証の証明：ファイルのバイト列のハッシュ）。
objectFor :: String -> Value
objectFor objectId =
    object
        [ "id" .= objectId
        , "file" .= digestHex (sha256 "envelope")
        ]


spec :: Spec
spec = describe "Infrastructure.Store.StateCache" $ do
    describe "NFR-SEC-008 9.13.1 読み書き" $ do
        it "NFR-SEC-008 reads back what it wrote" $
            withTempDir \root -> do
                writeStateCache key root cache
                readStateCache key root `shouldReturn` Just cache
        it
            "9.13.1 reads back a replayed state with its user registry and the verified objects"
            $ withTempDir \root -> do
                h <- closingHistory
                let
                    objectId = UUID.fromWords 1 2 3 4
                    written =
                        StateCache {
                            cacheTips = Set.singleton (sha256 "tip")
                            , cacheTxs = Set.singleton (Id (UUID.fromWords 5 6 7 8))
                            , cacheState = historyState h
                            , cacheObjects = Map.singleton objectId (Attestation (sha256 "envelope"))
                            }
                writeStateCache key root written
                readStateCache key root `shouldReturn` Just written
        it "uses a cache of the current format and OWL version (completeness of the checks below)" $
            withTempDir \root -> do
                placed
                    root
                    ["tips" .= [digestHex (sha256 "tx")], "txs" .= [txIdText], "objects" .= [objectFor txIdText]]
                fmap (\c -> (Set.size (cacheTips c), Set.size (cacheTxs c), Map.size (cacheObjects c)))
                    <$> readStateCache key root
                    `shouldReturn` Just (1, 1, 1)

    describe "9.13.1 使えないキャッシュは捨てる" $ do
        it "discards a cache of an older format, even if its state still decodes" $
            withTempDir \root -> do
                placed root ["format" .= (6 :: Int)]
                readStateCache key root `shouldReturn` Nothing
        it "discards a cache written by another OWL version" $
            withTempDir \root -> do
                placed root ["owl" .= ("0.0.0-other" :: String)]
                readStateCache key root `shouldReturn` Nothing
        it "discards the whole cache when one tip digest is malformed, instead of dropping that tip" $
            withTempDir \root -> do
                placed root ["tips" .= [digestHex (sha256 "tx"), "not-a-digest"]]
                readStateCache key root `shouldReturn` Nothing
        it "discards the whole cache when one transaction ID is malformed" $
            withTempDir \root -> do
                placed root ["txs" .= [txIdText, "not-a-uuid"]]
                readStateCache key root `shouldReturn` Nothing
        it "discards the whole cache when one object ID is malformed" $
            withTempDir \root -> do
                placed root ["objects" .= [objectFor txIdText, objectFor "not-a-uuid"]]
                readStateCache key root `shouldReturn` Nothing
        it "discards the whole cache when one object's file digest is malformed" $
            withTempDir \root -> do
                placed
                    root
                    [ "objects"
                        .= [ object
                                [ "id" .= txIdText
                                , "file" .= ("not-a-digest" :: String)
                                ]
                           ]
                    ]
                readStateCache key root `shouldReturn` Nothing
        it "discards a cache that lists the same object twice (no silent choice between them)" $
            withTempDir \root -> do
                placed root ["objects" .= [objectFor txIdText, objectFor txIdText]]
                readStateCache key root `shouldReturn` Nothing
        it "discards a cache that lists the same transaction or tip twice" $
            withTempDir \root -> do
                placed root ["txs" .= [txIdText, txIdText]]
                readStateCache key root `shouldReturn` Nothing
                placed root ["tips" .= [digestHex (sha256 "tx"), digestHex (sha256 "tx")]]
                readStateCache key root `shouldReturn` Nothing
        it "NFR-SEC-008 discards a cache whose ciphertext is damaged or sealed with another key" $
            withTempDir \root -> do
                writeStateCache key root cache
                bytes <- BS.readFile (stateCachePath root)
                BS.writeFile (stateCachePath root) (BS.take 30 bytes <> BS.map (+ 1) (BS.drop 30 bytes))
                readStateCache key root `shouldReturn` Nothing
                writeStateCache (BA.convert (BS.replicate 32 8)) root cache
                readStateCache key root `shouldReturn` Nothing
                BS.writeFile (stateCachePath root) "short"
                readStateCache key root `shouldReturn` Nothing

    describe "9.13.1 書けなくても帳簿の処理を止めない" $ do
        it "returns without an exception and leaves no temporary file when the cache cannot be replaced" $
            withTempDir \root -> do
                -- 置き換え先がフォルダなので、名前の変更が失敗する
                createDirectoryIfMissing True (stateCachePath root)
                writeStateCache key root cache
                doesDirectoryExist (stateCachePath root) `shouldReturn` True
                listDirectory (takeDirectory (stateCachePath root)) `shouldReturn` ["state.bin"]
        it "returns without an exception when the cache folder cannot be made" $
            withTempDir \root -> do
                createDirectoryIfMissing True (takeDirectory (takeDirectory (stateCachePath root)))
                BS.writeFile (takeDirectory (stateCachePath root)) "a file where the folder should be"
                writeStateCache key root cache
                readStateCache key root `shouldReturn` Nothing
        it "replaces the previous cache as a whole" $
            withTempDir \root -> do
                writeStateCache key root cache
                h <- closingHistory
                let
                    newer = cache {cacheState = historyState h}
                writeStateCache key root newer
                readStateCache key root `shouldReturn` Just newer
