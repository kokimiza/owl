module Interface.Catalog.TokenSpec (spec) where

import Test.Hspec

import Interface.Catalog.Token (isApproval)


spec :: Spec
spec = describe "FR-MEM-001 9.10.3 端末の参加の承認（[y/N]）" $ do
    it "accepts the answers the prompt offers, whatever the screen language" $
        filter isApproval ["y", "Y", "yes", " y\r", "はい"] `shouldBe` ["y", "Y", "yes", " y\r", "はい"]
    it "does not approve anything else, including an empty answer (the default is No)" $
        filter isApproval ["", "n", "N", "no", "いいえ", "yy", "ye s", "approve"] `shouldBe` []
