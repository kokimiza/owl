-- | 状態キャッシュ（設計書 9.13.1）：形式の版と OWL の版が合わないキャッシュは使わない。
module Infrastructure.Store.StateCacheSpec (spec) where

import Data.Aeson (object, (.=))
import Data.ByteArray (ScrubbedBytes)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.Aeson qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set

import Domain.Book (emptyBookState)
import Infrastructure.Codec (Stored (..))
import Infrastructure.Store.StateCache
import Paths_owl (version)
import Support.TempDir (withTempDir)

import Infrastructure.Crypto qualified as Crypto


key :: ScrubbedBytes
key = BA.convert (BS.replicate 32 7)


cache :: StateCache
cache = StateCache Set.empty Set.empty emptyBookState


-- | 形式の版と OWL の版を指定して、キャッシュのファイルを直接置く。
placed :: FilePath -> Int -> String -> IO ()
placed root format owl = do
    let
        plain =
            LBS.toStrict
                ( Aeson.encode
                    ( object
                        [ "format" .= format
                        , "owl" .= owl
                        , "tips" .= ([] :: [String])
                        , "txs" .= ([] :: [String])
                        , "state" .= toStored emptyBookState
                        ]
                    )
                )
    sealed <- Crypto.seal key "owl/state-cache/1" plain
    case sealed of
        Left e -> expectationFailure e
        Right (nonce, cipher) -> do
            createDirectoryIfMissing True (takeDirectory (stateCachePath root))
            BS.writeFile (stateCachePath root) (nonce <> cipher)


spec :: Spec
spec = describe "Infrastructure.Store.StateCache" $ do
    it "NFR-SEC-008 reads back what it wrote" $
        withTempDir \root -> do
            writeStateCache key root cache
            readStateCache key root `shouldReturn` Just cache
    it "uses a cache of the current format and OWL version (completeness of the check below)" $
        withTempDir \root -> do
            placed root 2 (showVersion version)
            readStateCache key root `shouldReturn` Just cache
    it "discards a cache of an older format, even if its state still decodes" $
        withTempDir \root -> do
            placed root 1 (showVersion version)
            readStateCache key root `shouldReturn` Nothing
    it "discards a cache written by another OWL version" $
        withTempDir \root -> do
            placed root 2 "0.0.0-other"
            readStateCache key root `shouldReturn` Nothing
