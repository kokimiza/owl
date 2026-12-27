module Domain.Redaction.ConcealmentSpec (spec) where

import Data.Data (Data)
import Data.Text (Text)
import Test.Hspec

import Domain.Redaction.Concealment


-- | 抹消できる欄（@memo@・@rawCells@）と、できない欄を持つ記録。
data Sample = Sample {
    memo :: Maybe Text
    , rawCells :: [Text]
    , code :: Text
    , amount :: Integer
    , inner :: [Sample]
    }
    deriving stock (Data, Eq, Show)


spec :: Spec
spec = describe "the wording of values that can be erased" $ do
    let
        sample = Sample (Just "甲") ["1", ""] "1101" 100 []
        same = isSameButForWording sample
    it "FR-EYR-030 looks past the wording of the values that can be erased" $
        same sample {memo = Just "乙", rawCells = ["2", ""]} `shouldBe` True
    it "FR-EYR-030 looks past the wording at any depth" $
        isSameButForWording sample {inner = [sample]} sample {inner = [sample {memo = Just "乙"}]}
            `shouldBe` True
    it "tells whether anything is written there" $ do
        same sample {memo = Nothing} `shouldBe` False
        same sample {memo = Just ""} `shouldBe` False
        same sample {rawCells = ["1", "2"]} `shouldBe` False
        same sample {rawCells = ["1"]} `shouldBe` False
    it "compares every other value, down to the records inside" $ do
        same sample {code = "1102"} `shouldBe` False
        same sample {amount = 101} `shouldBe` False
        isSameButForWording sample {inner = [sample]} sample {inner = [sample {code = "1102"}]}
            `shouldBe` False
    it "lists what is written in the values that can be erased, in order and at any depth" $ do
        wordingOf sample `shouldBe` ["甲", "1"]
        wordingOf sample {memo = Nothing, inner = [sample {memo = Just "乙"}]} `shouldBe` ["1", "乙", "1"]
        wordingOf sample {memo = Just "", rawCells = []} `shouldBe` []
