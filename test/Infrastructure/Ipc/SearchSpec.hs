-- | 探索検索の IPC（FR-SRH-010）：Rust の実装と同じ符号化の例（@proto/owl/search/v1/vectors.txt@）で確かめる。
module Infrastructure.Ipc.SearchSpec (spec) where

import Data.ByteString (ByteString)
import Data.Char (digitToInt, isHexDigit)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Infrastructure.Ipc.Search
import Infrastructure.Ipc.Wire (bytes, message, varint)
import Query.ExploratorySearch


loadVectors :: IO (Map.Map (String, String) ByteString)
loadVectors = do
    contents <- T.unpack . TE.decodeUtf8 <$> BS.readFile "proto/owl/search/v1/vectors.txt"
    pure $
        Map.fromList
            [ ((direction, name), unhex hex)
            | [direction, name, hex] <- map words (lines contents)
            , take 1 direction /= "#"
            ]
    where
        unhex = BS.pack . pairs . filter isHexDigit
        pairs (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : pairs rest
        pairs _ = []


vector :: String -> String -> IO ByteString
vector direction name =
    loadVectors
        >>= maybe (fail ("no vector " <> direction <> " " <> name)) pure . Map.lookup (direction, name)


build :: B.Builder -> ByteString
build = BS.toStrict . B.toLazyByteString


spec :: Spec
spec = do
    describe "encodeToSearch" do
        it "FR-SRH-010 encodes a query as in the shared vectors" do
            q <- either (fail . show) pure (mkExploreQuery "toner" 10)
            v <- vector "owl-to-search" "query"
            encodeToSearch (SendQuery q) `shouldBe` v
        it "FR-SRH-010 encodes a document with its kind, identifier and text" do
            -- 例の識別子は e-1 なので、同じ形の欄を UUID の識別子で組み立てて比べる
            let
                u = UUID.fromWords 1 2 3 4
                d = SearchDocument (EvidenceKey (Id u)) "コピー"
                field =
                    message 1 (bytes 1 (TE.encodeUtf8 (UUID.toText u)) <> varint 2 1 <> bytes 3 (TE.encodeUtf8 "コピー"))
            encodeToSearch (SendDocument d) `shouldBe` build field
            v <- vector "owl-to-search" "document"
            -- 例と同じ値なら同じバイト列になる（識別子だけ差し替える）
            BS.drop 7 v `shouldBe` BS.drop (2 + 2 + 36) (encodeToSearch (SendDocument d))
        it "FR-SRH-013 encodes the end of the documents as in the shared vectors" do
            v <- vector "owl-to-search" "seal"
            encodeToSearch SealDocuments `shouldBe` v
        it "FR-SRH-010 marks journal documents with their kind" do
            let
                d = SearchDocument (JournalKey (Id (UUID.fromWords 1 2 3 4))) "摘要"
            encodeToSearch (SendDocument d) `shouldSatisfy` BS.isInfixOf (BS.pack [0x10, 0x02])

    describe "decodeFromSearch" do
        it "FR-SRH-010 reads the shared vectors" do
            hello <- vector "search-to-owl" "hello"
            decodeFromSearch hello `shouldBe` Just (SearchHello 1 (BS.pack [0 .. 31]))
            results <- vector "search-to-owl" "results"
            decodeFromSearch results `shouldBe` Just (SearchResults [("e-1", 1.5), ("a", 0.25)])
            none <- vector "search-to-owl" "no-results"
            decodeFromSearch none `shouldBe` Just (SearchResults [])
            dup <- vector "search-to-owl" "rejected-duplicate-id"
            decodeFromSearch dup `shouldBe` Just (SearchRefused RejectedDuplicate)
        it "FR-SRH-010 reads every rejection reason" do
            [decodeFromSearch (build (message 3 (varint 1 n))) | n <- [1 .. 6]]
                `shouldBe` map (Just . SearchRefused) [minBound .. maxBound]
        it "FR-SRH-010 refuses an unknown or missing rejection reason" do
            decodeFromSearch (build (message 3 (varint 1 7))) `shouldBe` Nothing
            decodeFromSearch (build (message 3 mempty)) `shouldBe` Nothing
        it "FR-SRH-010 refuses a hello whose token is not 32 bytes" do
            decodeFromSearch (build (message 1 (varint 1 1 <> bytes 2 (BS.replicate 31 0)))) `shouldBe` Nothing
            decodeFromSearch (build (message 1 (varint 1 1 <> bytes 2 (BS.replicate 33 0)))) `shouldBe` Nothing
        it "FR-SRH-010 refuses a hello whose version does not fit" do
            decodeFromSearch (build (message 1 (varint 1 (2 ^ (32 :: Int)) <> bytes 2 (BS.replicate 32 0))))
                `shouldBe` Nothing
        it "FR-SRH-010 refuses a candidate with an identifier that is not UTF-8" do
            decodeFromSearch (build (message 2 (message 1 (bytes 1 (BS.pack [0xff, 0xfe])))))
                `shouldBe` Nothing
        it "FR-SRH-010 refuses a score of the wrong width" do
            decodeFromSearch (build (message 2 (message 1 (bytes 1 "a" <> varint 2 3)))) `shouldBe` Nothing
        it "reads a candidate without a score as score zero (the proto3 default)" do
            decodeFromSearch (build (message 2 (message 1 (bytes 1 "a"))))
                `shouldBe` Just (SearchResults [("a", 0)])
        it "FR-SRH-013 reads progress and readiness as in the shared vectors" do
            progress <- vector "search-to-owl" "progress"
            decodeFromSearch progress `shouldBe` Just (SearchProgress 64)
            ready <- vector "search-to-owl" "ready"
            decodeFromSearch ready `shouldBe` Just (SearchReady 3)
            empty <- vector "search-to-owl" "ready-empty"
            decodeFromSearch empty `shouldBe` Just (SearchReady 0)
        it "FR-SRH-013 refuses a count that does not fit or has the wrong type" do
            decodeFromSearch (build (message 4 (varint 1 (2 ^ (32 :: Int))))) `shouldBe` Nothing
            decodeFromSearch (build (message 5 (bytes 1 "x"))) `shouldBe` Nothing
            decodeFromSearch (build (message 6 mempty)) `shouldBe` Nothing
        it "FR-SRH-010 refuses garbage and empty messages" do
            decodeFromSearch (BS.pack [0xff, 0xff]) `shouldBe` Nothing
            decodeFromSearch BS.empty `shouldBe` Nothing
