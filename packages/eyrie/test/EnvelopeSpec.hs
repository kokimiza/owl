-- | 封筒と詰め物、まとめたファイル（設計書 2.1、2.8）。
module EnvelopeSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import Test.Hspec
import Test.QuickCheck hiding (total)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS

import Eyrie.Digest (standardMethods)
import Eyrie.Envelopes (KeyRing (..), Opened (..), openBatch, openOne)
import Eyrie.Failure
import Eyrie.Format.Envelope
import Eyrie.Format.Pack
import Eyrie.Format.Padding
import Eyrie.Name
import FormatSamples


spec :: Spec
spec = do
    describe "詰め物（FR-EYR-122）" do
        it "丸めた長さは、指数の桁数だけ上の桁を残した、元の長さ以上で最小の値になる" $
            for_ [2 .. 5000] \size -> (size, paddedLength size) `shouldBe` (size, roundedByHand size)
        it "200 バイト以上なら、増えるのは 8% 未満" $
            [size | size <- [200 .. 200000], paddedLength size * 100 >= size * 108] `shouldBe` []
        it "どの長さでも、詰めて外すと元に戻る" $ for_ [0 .. 600] \size -> do
            let
                content = BS.replicate size 0
            unpad (pad content) `shouldBe` Just content
            BS.length (pad content) `shouldBe` paddedLength (size + 1)
        it "印がない、印が違う、長さが丸めた値でないものを断る" do
            unpad "" `shouldBe` Nothing
            unpad (BS.replicate 32 0) `shouldBe` Nothing
            unpad "abc\x81" `shouldBe` Nothing
            unpad (pad (BS.replicate 40 1) <> BS.replicate 40 0) `shouldBe` Nothing
            unpad (BS.dropEnd 1 (pad (BS.replicate 32 1))) `shouldBe` Nothing

    describe "封筒をまとめて開く" do
        let
            ring =
                KeyRing
                    ( \record wanted -> pure (Right (if nameOfKey record theKey == Just wanted then Just theKey else Nothing))
                    )
                    standardMethods
            outcome = \case
                Opened _ c -> Right c
                Locked key -> Left (Left key)
                Illegible reason -> Left (Right reason)
            each bytes = either (fail . show) (pure . outcome) =<< openOne ring theRecord bytes
            batches [] = pure []
            batches (x : xs) = do
                (group, rest) <- openBatch ring theRecord x xs >>= either (fail . show) pure
                length group `shouldSatisfy` (\n -> n >= 1 && n <= 16)
                (map outcome group <>) <$> batches rest
        it "照合の結果と失敗の順は、破損・別の鍵・別の記録が混じっても逐次と一致する" $
            forAll (vectorOf 3 anyBody) \bodies -> ioProperty do
                good <- traverse (either (fail . show) pure . sealedBytes) bodies
                locked <- made (sealEnvelope ForCommit (aKey 9) theRecord (nameOf 9) (nonceOf 1) "別の鍵")
                foreign' <- made (sealEnvelope ForCommit theKey otherRecord (nameOf 8) (nonceOf 2) "別の記録")
                let
                    mixed = good <> map (<> "x") good <> [locked, foreign', ""] <> good
                    bytes = concat (replicate 6 good) <> mixed
                serial <- traverse each bytes
                concurrent <- batches bytes
                pure (concurrent == serial)
        it "大きな封筒を先読みせず、次の組に残す" $ forAll anyBody \body -> ioProperty do
            good <- either (fail . show) pure (sealedBytes body)
            let
                large = good <> BS.replicate (256 * 1024) 0
            (group, rest) <- openBatch ring theRecord good [large, good] >>= either (fail . show) pure
            pure (length group == 1 && rest == [large, good])

    describe "封筒（FR-EYR-022〜026）" do
        it "用途と鍵と記録が同じときだけ開く" $ for_ [minBound .. maxBound] \purpose -> do
            bytes <- enveloped purpose
            openEnvelope purpose theKey theRecord bytes `shouldBe` Right (nameOf 1, "中身のバイト列")
            for_ (filter (/= purpose) [minBound .. maxBound]) \other ->
                openEnvelope other theKey theRecord bytes `isLeftWith` NotAuthentic
            openEnvelope purpose theKey otherRecord bytes `isLeftWith` OtherRecord
        it "FR-EYR-129 写しは、書いた名前と用途と端末の鍵が同じときだけ開く" do
            let
                deskKey n = maybe (fail "端末の鍵") pure (deviceKey (BA.convert (BS.replicate 32 n)))
            ours <- deskKey 1
            theirs <- deskKey 2
            bytes <- maybe (fail "封") pure (sealCopy ForCopyIndex ours theRecord (nameOf 1) (nonceOf 1) "中身")
            openCopy ForCopyIndex ours theRecord (nameOf 1) bytes `shouldBe` Just "中身"
            openCopy ForCopyIndex ours theRecord (nameOf 2) bytes `shouldBe` Nothing
            openCopy ForCopyBodies ours theRecord (nameOf 1) bytes `shouldBe` Nothing
            openCopy ForCopyIndex theirs theRecord (nameOf 1) bytes `shouldBe` Nothing
            openCopy ForCopyIndex ours otherRecord (nameOf 1) bytes `shouldBe` Nothing
        it "違う鍵なら、求めている鍵の名前を返す" do
            bytes <- enveloped ForCommit
            wanted <- maybe (fail "鍵の名前を作れない") pure (nameOfKey theRecord theKey)
            openEnvelope ForCommit (aKey 7) theRecord bytes `isLeftWith` WrongKey wanted
            (headerKey <$> readHeader bytes) `shouldBe` Right wanted
        it "鍵の名前は、鍵と記録の両方で変わる" do
            let
                names = [nameOfKey inRecord key | inRecord <- [theRecord, otherRecord], key <- [aKey 1, aKey 2]]
            length (mapMaybe id names) `shouldBe` 4
            and [a /= b | (i, a) <- numbered names, (j, b) <- numbered names, i < j] `shouldBe` True
        it "知らない版と方式は、破損ではなく「新しい」（NFR-EYR-008）" do
            bytes <- enveloped ForCommit
            for_ [(5, FormatVersion), (6, CipherSuite), (7, PaddingRule)] \(at, novelty) ->
                openEnvelope ForCommit theKey theRecord (BS.take at bytes <> "\x02" <> BS.drop (at + 1) bytes)
                    `isLeftWith` Newer (novelty 2)
        it "どこで切れても断る" do
            bytes <- enveloped ForCommit
            for_ [0 .. BS.length bytes - 1] \size ->
                either (const True) (const False) (openEnvelope ForCommit theKey theRecord (BS.take size bytes))
                    `shouldBe` True
            openEnvelope ForCommit theKey theRecord (bytes <> "\0") `isLeftWith` NotAuthentic
        it "同じ長さの桁の中身は、同じ大きさになる" do
            sizes <- traverse (fmap BS.length . envelopedWith . flip BS.replicate 1) [1025 .. 1050]
            length (filter (== minimum sizes) sizes) `shouldSatisfy` (> 20)

    describe "まとめたファイル（FR-EYR-043）" do
        it "並べた封筒を、順に取り出せる" $ forAll (listOf someBytes) \envelopes ->
            readPack (renderPack envelopes) === (envelopes, Nothing)
        it "FR-EYR-101 どこで切れても、封筒の境目でも、読めた所までと、壊れていることを返す" $
            forAll (listOf1 someBytes) \envelopes ->
                let
                    whole = renderPack envelopes
                    results = [(cut, readPack (BS.dropEnd cut whole)) | cut <- [1 .. BS.length whole - 13]]
                in
                    conjoin
                        [ counterexample (show cut) $
                            (trouble === Just (Broken CutShort))
                                .&&. property (length found < length envelopes)
                                .&&. property (found `isPrefixOf` envelopes)
                        | (cut, (found, trouble)) <- results
                        ]
        it "数より後ろに何かあれば、壊れている" do
            readPack (renderPack ["one"] <> renderPack ["two"]) `shouldBe` (["one"], Just (Broken BadLength))
        it "印と版を確かめる" do
            readPack "" `shouldBe` ([], Just (Broken NotAnEnvelope))
            readPack "eyriepak" `shouldBe` ([], Just (Broken CutShort))
            readPack "eyriepak\x02" `shouldBe` ([], Just (Newer (FormatVersion 2)))
    where
        enveloped purpose = made (sealEnvelope purpose theKey theRecord (nameOf 1) (nonceOf 1) "中身のバイト列")
        envelopedWith = made . sealEnvelope ForCommit theKey theRecord (nameOf 1) (nonceOf 1)
        made = maybe (fail "封をできない") pure
        otherRecord = expected "記録の名前" (recordName (BS.replicate 16 0x12))
        numbered = zip [0 :: Int ..]


someBytes :: Gen ByteString
someBytes = BS.pack <$> resize 40 (listOf arbitrary)


-- | 上から、指数の二進の桁数＋1 桁だけを残した数のうち、元の長さ以上で最小のもの。
roundedByHand :: Int -> Int
roundedByHand size = minimum [n | n <- [size .. 2 * size], n `mod` step == 0]
    where
        exponentOf n = length (takeWhile (<= n) (iterate (* 2) 2))
        step = 2 ^ max 0 (exponentOf size - exponentOf (exponentOf size) - 1)
