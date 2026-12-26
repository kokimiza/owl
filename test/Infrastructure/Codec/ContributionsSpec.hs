-- | 表示行の寄与明細の保存（設計書 6.12・9.13.5）：詰めた持ち方が、記録にも写しにも現れないこと。
module Infrastructure.Codec.ContributionsSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Aeson.Types qualified as Aeson
import Data.UUID.Types qualified as UUID

import Domain.Reporting (Contributions, contributionList, packContributions)
import Domain.Shared.Id (Id (..), LineId (..))
import Domain.Shared.Money (Currency (JPY), Money (..))
import Infrastructure.Codec.Compact (decodeCompact, encodeCompact)
import Infrastructure.Codec.Stored (Stored (..), parseStored)
import Support.Heap (deferredWithin)


spec :: Spec
spec = describe "Infrastructure.Codec.Contributions" $ do
    it "FR-TRC-021 6.12 writes the record the list of the lines writes, and reads it back" $
        for_ samples \lines' -> do
            toStored (packContributions lines') `shouldBe` toStored lines'
            (contributionList <$> parseStored (toStored lines')) `shouldBe` Right lines'
    it "refuses a record that is not a list of lines and amounts" $
        for_ [Aeson.Null, Aeson.String "x", Aeson.toJSON [[1 :: Int]]] \broken ->
            either (const True) (const False) (parseStored @Contributions broken) `shouldBe` True
    it "9.13.5 writes the copy the list of the lines writes, and reads it back" $
        for_ samples \lines' -> do
            encodeCompact (packContributions lines') `shouldBe` encodeCompact lines'
            (contributionList <$> decodeCompact (encodeCompact lines')) `shouldBe` Just lines'
    it "12.4 NFR-PRF-006 leaves nothing deferred in what it has read" $
        for_ samples \lines' -> do
            fromRecord <- either fail pure (parseStored @Contributions (toStored lines'))
            deferredWithin 5 fromRecord `shouldReturn` []
            fromCopy <-
                maybe (fail "unreadable copy") pure (decodeCompact @Contributions (encodeCompact lines'))
            deferredWithin 5 fromCopy `shouldReturn` []
    where
        samples = [[], [line 1 1000, line 2 (-1000)], [line 1 5, line 2 (10 ^ (30 :: Int))]]
        line number amount = (LineId (Id (UUID.fromWords64 1 2)) number, Money JPY amount)
