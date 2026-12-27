-- | 利用者のラベル（設計書 6.14.1、FR-VER-001）。
module Domain.LabelSpec (spec) where

import Data.Either (isLeft, isRight)
import Data.Foldable (for_)
import Test.Hspec

import Data.Text qualified as T

import Domain.Label
import Support.Fixtures (expectRight, mkId)


spec :: Spec
spec = describe "FR-VER-001 6.14.1 ラベル" do
    describe "mkLabelName" do
        it "accepts names of letters, digits, hyphens, underscores and dots, Japanese included" $
            for_ ["filed-2027", "close_check.v2", "申告済み-2027", "a"] \name ->
                fmap labelNameText (mkLabelName name) `shouldBe` Right name
        it "refuses names that are blank, too long, or hold other characters" $
            for_ ["", " ", "two words", "a/b", "x@y", T.replicate 65 "a", "tab\tname"] \name ->
                mkLabelName name `shouldSatisfy` isLeft
        it "accepts a name of 64 characters" $
            mkLabelName (T.replicate 64 "a") `shouldSatisfy` isRight
        it "refuses names that read like another reference or an option" $
            for_ ["TX-3f9a2c71", "tx-abc", "-force", "@2027"] \name ->
                mkLabelName name `shouldSatisfy` isLeft
    describe "decide" do
        let
            known = (`elem` [mkId 1, mkId 2])
        it "attaches a name to a Tx of the book" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            decide known (AttachLabel name (mkId 1)) emptyLabels `shouldBe` Right [LabelAttached name (mkId 1)]
        it "refuses a Tx that is not in the book" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            decide known (AttachLabel name (mkId 9)) emptyLabels `shouldBe` Left [UnknownLabelTarget (mkId 9)]
        it "never moves a name to another Tx, nor attaches it twice" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            let
                labelled = applyEvent emptyLabels (LabelAttached name (mkId 1))
            decide known (AttachLabel name (mkId 2)) labelled `shouldBe` Left [LabelTaken name [mkId 1]]
            decide known (AttachLabel name (mkId 1)) labelled `shouldBe` Left [LabelTaken name [mkId 1]]
        it "collects every failure" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            let
                labelled = applyEvent emptyLabels (LabelAttached name (mkId 1))
            decide known (AttachLabel name (mkId 9)) labelled
                `shouldBe` Left [UnknownLabelTarget (mkId 9), LabelTaken name [mkId 1]]
    describe "applyEvent" do
        it "keeps both Txs when branches attached the same name, for resolution to refuse as ambiguous" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            let
                merged = foldl' applyEvent emptyLabels [LabelAttached name (mkId 1), LabelAttached name (mkId 2)]
            findLabel name merged `shouldBe` [mkId 1, mkId 2]
            foldl' applyEvent emptyLabels [LabelAttached name (mkId 2), LabelAttached name (mkId 1)]
                `shouldBe` merged
            applyEvent merged (LabelAttached name (mkId 1)) `shouldBe` merged
            allLabels merged `shouldBe` [(name, [mkId 1, mkId 2])]
        it "finds nothing for a name never attached" $ do
            name <- expectRight "a label name" (mkLabelName "filed-2027")
            findLabel name emptyLabels `shouldBe` []
