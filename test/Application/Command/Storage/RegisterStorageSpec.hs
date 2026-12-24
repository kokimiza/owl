module Application.Command.Storage.RegisterStorageSpec (spec) where

import Test.Hspec

import Application.Command.Env (committedState)
import Application.Command.Storage.RegisterStorage
import Application.Port.Storage.RegisterStorage
import Support.AppFixtures (bookCreated, envOn, expectCommitted, isRejected)

import Domain.Storage qualified as S


spec :: Spec
spec = describe "registerStorage" do
    it "ST6 refuses a second logical ID for the same disk" do
        state <- bookCreated
        identity <- maybe (fail "identity") pure (S.mkStorageIdentity "volume")
        let
            request = RegisterStorageRequest (S.StorageInput S.LocalFilesystem identity mempty [])
        registered <- expectCommitted (registerStorage (envOn 2) state request)
        isRejected (registerStorage (envOn 3) (committedState registered) request) `shouldBe` True
