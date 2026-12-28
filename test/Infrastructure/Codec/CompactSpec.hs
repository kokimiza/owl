-- | 派生データのための速く読める表現（設計書 9.13.5）：往復・壊れた入力・型の形の指紋。
module Infrastructure.Codec.CompactSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Test.Hspec
import Test.QuickCheck

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Authority (Permission)
import Domain.Event (DomainEvent)
import Domain.Shared.Money (Currency (JPY), Money (..))
import Infrastructure.Codec.Compact
import Support.History (History (..), richHistory)
import Support.TypeWalk (variants)

import Infrastructure.Codec.CompactSpec.Reordered qualified as Reordered


data Sample = Sample {shared :: Text, earlier :: Int, later :: Int}
    deriving stock Generic


spec :: Spec
spec = describe "Infrastructure.Codec.Compact" $ do
    describe "9.13.5 書いて読むと元と等しい" $ do
        it "returns every event of a book that uses every use case" $ do
            events <- historyEvents <$> richHistory
            length events `shouldSatisfy` (> 30)
            decodeCompact (encodeCompact events) `shouldBe` Just events
        it "returns every constructor of every event, and of the values three levels inside" $ do
            let
                events = variants 4 :: [DomainEvent]
            length events `shouldSatisfy` (> 200)
            for_ events \event -> decodeCompact (encodeCompact event) `shouldBe` Just event
        it "returns every permission, with the devices, people and passkeys it names" $ do
            let
                permissions = variants 4 :: [Permission]
            Set.size (Set.fromList permissions) `shouldSatisfy` (>= 10)
            for_ permissions \permission -> decodeCompact (encodeCompact permission) `shouldBe` Just permission
        it "FR-MNY-001 returns amounts beyond 64 bits, and the boundaries where the encoding changes" $ do
            let
                bits = [0, 1, 6, 7, 8, 55, 56, 57, 62, 63, 64, 65, 200] :: [Int]
                edges = [sign * (2 ^ n + d) | n <- bits, d <- [-1, 0, 1], sign <- [1, -1]] :: [Integer]
            decodeCompact (encodeCompact (map (Money JPY) edges)) `shouldBe` Just (map (Money JPY) edges)
        it "property: returns any integer, text and identifier, repeated or not" $
            property $ \(ns :: [Integer]) (words' :: [String]) (us :: [(Word, Word)]) ->
                let
                    texts = map T.pack words'
                    -- 二度以上現れるものは辞書に入る
                    value =
                        ( ns
                        , texts <> texts
                        , [UUID.fromWords64 (fromIntegral a) (fromIntegral b) | (a, b) <- us <> take 2 us]
                        )
                in
                    fmap (\(a, b, c) -> (a, b, c :: [UUID])) (decodeCompact (encodeCompact value))
                        === Just (ns, texts <> texts, thd value)
        it "writes a repeated text once" $ do
            let
                long = T.replicate 100 "摘要"
                size n = BS.length (encodeCompact (replicate n long))
            size 50 - size 2 `shouldSatisfy` (< 100)

    describe "9.13.5 読めない入力は、値を作らずに断る" $ do
        it "refuses every shortened input and any continuation" $ do
            events <- take 12 . historyEvents <$> richHistory
            let
                bytes = encodeCompact events
                reads' b = decodeCompact b :: Maybe [DomainEvent]
            for_ [0 .. BS.length bytes - 1] \n -> reads' (BS.take n bytes) `shouldSatisfy` isNothing
            reads' (bytes <> "\0") `shouldSatisfy` isNothing
        it "property: never fails otherwise on arbitrary bytes" $
            property $ \(bytes :: [Int]) ->
                let
                    input = BS.pack (map fromIntegral bytes)
                in
                    -- 評価しきって、部分関数や範囲の外の読取りがないことを確かめる
                    maybe 0 (length . show) (decodeCompact input :: Maybe [DomainEvent]) `seq` True
        it "refuses a number of an entry that the dictionary does not have, and an unknown constructor" $ do
            -- 辞書は空、本文は 1 番を指す
            (decodeCompact (BS.pack [0, 0, 1]) :: Maybe Text) `shouldBe` Nothing
            (decodeCompact (BS.pack [0, 0, 1]) :: Maybe Bool) `shouldBe` Just True
            (decodeCompact (BS.pack [0, 0, 2]) :: Maybe Bool) `shouldBe` Nothing
        it "refuses a value outside the range of the type" $ do
            let
                beyond = toInteger (maxBound @Int64) + 1
            (decodeCompact (encodeCompact beyond) :: Maybe Int) `shouldBe` Nothing
            (decodeCompact (encodeCompact (toInteger (maxBound @Int64))) :: Maybe Int) `shouldBe` Just maxBound
            -- 2 の 32 乗（7 ビットずつ）
            (decodeCompact (BS.pack [0, 0, 0x80, 0x80, 0x80, 0x80, 0x10]) :: Maybe Word32) `shouldBe` Nothing
            (decodeCompact (encodeCompact (1 :: Integer, 0 :: Integer)) :: Maybe Rational) `shouldBe` Nothing
        it "refuses a set or a map whose keys are out of order or repeated" $ do
            let
                set xs = decodeCompact (encodeCompact (xs :: [Integer])) :: Maybe (Set Integer)
                table xs = decodeCompact (encodeCompact (xs :: [(Integer, Integer)])) :: Maybe (Map Integer Integer)
            set [1, 2] `shouldBe` Just (Set.fromList [1, 2])
            set [2, 1] `shouldBe` Nothing
            set [1, 1] `shouldBe` Nothing
            table [(1, 5), (2, 4)] `shouldBe` Just (Map.fromList [(1, 5), (2, 4)])
            table [(1, 5), (1, 4)] `shouldBe` Nothing

    describe "9.13.5 型の形の指紋" $ do
        it "differs when the fields of a type are reordered, even deep inside" $ do
            compactFingerprint @Sample `shouldNotBe` compactFingerprint @Reordered.Sample
            compactFingerprint @[Maybe Sample] `shouldNotBe` compactFingerprint @[Maybe Reordered.Sample]
            compactFingerprint @(Map Text Sample) `shouldNotBe` compactFingerprint @(Map Text Reordered.Sample)
        it "is the same for the same type" $
            compactFingerprint @[DomainEvent] `shouldBe` compactFingerprint @[DomainEvent]
    where
        thd (_, _, c) = c
        historyEvents = concatMap (toList . snd) . historyTxs
