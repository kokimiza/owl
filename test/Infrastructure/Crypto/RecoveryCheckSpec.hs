-- | 復旧コードを書き留めたことの確かめ（設計書 9.8.5）。
module Infrastructure.Crypto.RecoveryCheckSpec (spec) where

import Control.Monad (replicateM)
import Data.ByteString (ByteString)
import Test.Hspec

import Data.ByteString.Char8 qualified as BC
import Data.Set qualified as Set

import Infrastructure.Crypto.Recovery (RecoveryCode, readRecoveryCode)
import Infrastructure.Crypto.RecoveryCheck
import Support.Fixtures (expectRight)


-- | 語がすべて違う 24 語（"aa"・"ab"…）。
distinctWords :: [ByteString]
distinctWords = [BC.pack [a, b] | a <- "ab", b <- ['a' .. 'l']]


codeOf :: [ByteString] -> IO RecoveryCode
codeOf = expectRight "the recovery code" . readRecoveryCode . BC.unwords


spec :: Spec
spec = describe "9.8.5 the words asked for to confirm the recovery code" $ do
    it "asks for a different pair each time, one word from each half" $ do
        code <- codeOf distinctWords
        asked <- replicateM 200 (chooseRecoveryCheck code)
        asked `shouldSatisfy` all (`elem` recoveryChecks code)
        recoveryChecks code
            `shouldSatisfy` all (\c -> askedFirst c <= 12 && 12 < askedSecond c && askedSecond c <= 24)
        length (recoveryChecks code) `shouldBe` 144
        -- 144 通りから 200 回。50 種類に満たないことは、偏りがなければ起こらない
        Set.size (Set.fromList asked) `shouldSatisfy` (> 50)
    it "never asks for the same word at both places" $ do
        -- 前半の 1 語目だけが、後半の語と違う
        code <- codeOf ("other" : replicate 23 "same")
        recoveryChecks code `shouldBe` [RecoveryCheck 1 j | j <- [13 .. 24]]
        asked <- replicateM 50 (chooseRecoveryCheck code)
        asked `shouldSatisfy` all ((== 1) . askedFirst)
    it "accepts exactly the words at the asked places, in order" $ do
        code <- codeOf distinctWords
        let
            check = RecoveryCheck 1 24
        isConfirmedBy check code "aa" "bl" `shouldBe` True
        [ (a, b)
          | (a, b) <- [("bl", "aa"), ("aa", "bk"), ("ab", "bl"), ("", "bl"), ("aa", "")]
          , isConfirmedBy check code a b
          ]
            `shouldBe` []
