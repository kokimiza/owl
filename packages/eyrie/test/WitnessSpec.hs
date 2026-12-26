-- | 位置の証言（設計書 2.7）。
module WitnessSpec (spec) where

import Data.Bits (xor)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Eyrie.Digest
import Eyrie.Failure
import Eyrie.Format.Body (mergeOf)
import Eyrie.Format.Envelope
import Eyrie.Format.Signature
import Eyrie.Format.Witness
import Eyrie.Name
import FormatSamples


spec :: Spec
spec = describe "位置の証言（FR-EYR-126）" do
    it "書いて読むと元に戻り、署名を確かめられる" do
        bytes <- made second
        (witness, signature) <- either (fail . show) pure (reopened bytes)
        witness `shouldBe` second
        checkedBy "author" (witnessMessage "sample/1" witness) signature `shouldBe` Genuine
        checkedBy "author" (witnessMessage "sample/1" first) signature `shouldBe` Forged
    it "どのバイトの改変も見つける" do
        bytes <- made second
        [ at
          | at <- [0 .. BS.length bytes - 1]
          , Right _ <-
                [reopened (BS.take at bytes <> BS.singleton (BS.index bytes at `xor` 1) <> BS.drop (at + 1) bytes)]
          ]
            `shouldBe` []
    it "直前の証言のダイジェストは、番号や先端が違えば変わる" do
        witnessDigest first `shouldNotBe` witnessDigest first {witnessNumber = 2}
        witnessDigest first `shouldNotBe` witnessDigest first {witnessHeads = Map.fromList [referenceOf 4]}
    it "名前は著者ごとに一つで、秘密がなければ当てられない" do
        one <- headerName <$> (header =<< made first)
        two <- headerName <$> (header =<< made second)
        one `shouldBe` two
        other <- headerName <$> (header =<< made first {witnessAuthor = (referenceOf 1, 1)})
        other `shouldNotBe` one
        elsewhere <-
            either
                (fail . show)
                pure
                (sealWitness standardMethods otherSecret theKey (nonceOf 0) first (sign first))
        (headerName <$> header elsewhere) >>= (`shouldNotBe` one)
        reopened elsewhere `isLeftWith` Broken NameDiffers
    it "証言をコミットとして、コミットを証言として開けない" do
        bytes <- made first
        opened bytes `isLeftWith` NotAuthentic
        commit <- either (fail . show) pure (sealedBytes (mergeOf theSecret theRecord (severalOf [1, 2])))
        reopened commit `isLeftWith` NotAuthentic
    it "先端のない証言と、負の数を持つ証言は書けない" do
        written first {witnessHeads = Map.empty} `isLeftWith` WouldNotRead (Broken Misshapen)
        written first {witnessCount = -1} `isLeftWith` WouldNotRead (Broken Misshapen)
    where
        first =
            Witness {
                witnessRecord = theRecord
                , witnessAuthor = (referenceOf 1, 0)
                , witnessNumber = 1
                , witnessPrevious = Nothing
                , witnessHeads = Map.fromList [referenceOf 2, referenceOf 3]
                , witnessCount = 18342
                }
        second = first {witnessNumber = 2, witnessPrevious = Just (witnessDigest first)}
        sign = signatureBy "author" . witnessMessage "sample/1"
        written witness = sealWitness standardMethods theSecret theKey (nonceOf 0) witness (sign witness)
        made = either (fail . show) pure . written
        reopened = openWitness standardMethods theSecret theKey theRecord
        header = either (fail . show) pure . readHeader
        otherSecret = expected "根の秘密" (rootSecret (BS.replicate 32 0x34))
