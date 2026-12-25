-- | 読む入力を実行せずに取り出せて、頼んだ入力だけから結果を作る部品（設計書 6.13.1・6.33.4）。
module Domain.Shared.ReadsSpec (spec) where

import Data.Functor.Identity (Identity (..))
import Test.Hspec

import Domain.Shared.Reads
import Domain.Shared.Validation (check, failure, ok, toEither)


-- | 値の型が違う二つの入力。
data Input v where
    Count :: Input Int
    Name :: Input String


nameOf :: Input v -> [String]
nameOf = \case
    Count -> ["count"]
    Name -> ["name"]


labelled :: Reads Input String
labelled = (\n s -> s <> show n) <$> reading Count <*> reading Name


spec :: Spec
spec = describe "6.13.1 6.33.4 読む入力の宣言" $ do
    it "lists the inputs without being given any value" $ do
        inputsOf nameOf labelled `shouldBe` ["count", "name"]
        inputsOf nameOf (pure () :: Reads Input ()) `shouldBe` []
    it "lists an input whose value does not affect the result" $
        inputsOf nameOf (reading Count *> reading Name) `shouldBe` ["count", "name"]
    it "builds the result from the given values" $
        runIdentity (runReads (\case Count -> Identity 3; Name -> Identity "n") labelled) `shouldBe` "n3"
    it "names every missing input, not only the first" $ do
        let
            missing :: Input v -> Either [String] v
            missing input = toEither (check False (concat (nameOf input)) *> failure [])
        toEither (runReads (\input -> either failure ok (missing input)) labelled)
            `shouldBe` Left ["count", "name"]
