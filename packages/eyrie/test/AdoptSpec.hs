-- | 空の場所への受け取り（設計書 5.7）。
module AdoptSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Eyrie
import Eyrie.Establish (adoptRecord)
import Eyrie.Testing.Disk
import Eyrie.Testing.Passbook
import Passbooks
import Sharing


spec :: Spec
spec = describe "空の場所へ受け取る" do
    it "FR-EYR-045 渡された根から始めて、同じ記録になる" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 3 >>= note "引き継ぐ"
        whole <- fst <$> onDisk disk opening
        envelopes <- everythingIn disk
        (got, new) <- onDisk emptyDisk \store ->
            adoptRecord passbook custodian store bookName (rootOf whole) envelopes >>= outcome
        answers (recordNow got) `shouldBe` answers whole
        again <- fst <$> onDisk new opening
        answers again `shouldBe` answers whole

    it "FR-EYR-045 違う根、届いていない根、開けない根からは、何も始めない" do
        (_, disk) <- onDisk emptyDisk \store -> founded store >>= deposits 1
        (_, other) <- onDisk emptyDisk founded
        whole <- fst <$> onDisk disk opening
        envelopes <- everythingIn disk
        fake <- everythingIn other
        for_
            [ (fake, custodian, RootNotAmong)
            , ([], custodian, RootNotAmong)
            , (drop 1 envelopes, custodian, RootNotAmong)
            ]
            \(sent, keys, wanted) -> do
                (result', later) <- onDisk emptyDisk \store -> adoptRecord passbook keys store bookName (rootOf whole) sent
                fmap (const ()) result' `shouldBe` Left wanted
                Map.keys (filesOf later) `shouldBe` []
        (locked, _) <- onDisk emptyDisk \store ->
            adoptRecord passbook (custodyOf bookName []) store bookName (rootOf whole) envelopes
        case locked of
            Left (RootLocked _) -> pure ()
            unexpected -> expectationFailure (show (fmap (const ()) unexpected))

    it "すでに記録がある場所には、受け取らない" do
        (_, disk) <- onDisk emptyDisk founded
        whole <- fst <$> onDisk disk opening
        envelopes <- everythingIn disk
        (result', later) <- onDisk disk \store -> adoptRecord passbook custodian store bookName (rootOf whole) envelopes
        fmap (const ()) result' `shouldBe` Left PlaceTaken
        filesOf later `shouldBe` filesOf disk
        -- 別の記録があるときも同じ
        (_, another) <- onDisk emptyDisk founded
        (other, untouched) <- onDisk another \store -> adoptRecord passbook custodian store bookName (rootOf whole) envelopes
        fmap (const ()) other `shouldBe` Left PlaceTaken
        filesOf untouched `shouldBe` filesOf another
