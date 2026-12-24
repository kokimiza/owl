module Application.Command.Storage.VerifyOriginalSpec (spec) where

import Test.Hspec

import Application.Command.Env (freshId)
import Application.Command.Storage.VerifyOriginal
import Application.Port.Storage.VerifyOriginal
import Support.AppFixtures (bookCreated, envOn, isRejected)

import Domain.Evidence qualified as E


spec :: Spec
spec = describe "verifyOriginal" do
    it "ST4 rejects a matching digest for an unknown location" do
        state <- bookCreated
        let
            env = envOn 2
            hash = E.hashContent "data"
            request = VerifyOriginalRequest (freshId 3 env) hash (Right hash)
        isRejected (verifyOriginal env state request) `shouldBe` True
