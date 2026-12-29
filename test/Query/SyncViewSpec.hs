-- | 同期のプロセスの様子（FR-SYN-009）。
module Query.SyncViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Test.Hspec

import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..))
import Query.NetworkPulse
import Query.SyncView
import Support.Store (otherPeer, testPeer)


spec :: Spec
spec = describe "syncView" $ do
    let
        started = UTCTime (fromGregorian 2026 12 14) 0
        now = addUTCTime 5 started
        pulse = foldl' (flip (observe started)) emptyPulse
    it "FR-SYN-009 is not online until hushway says it is listening" $ do
        syncLink (syncView started now [] emptyPulse) `shouldBe` EngineAbsent
        syncLink (syncView started now [] (pulse [Listening "127.0.0.1:1"])) `shouldBe` Online
    it "FR-SYN-009 lists an authenticated device once however many connections it has" $
        syncPeers
            ( syncView started now [] $
                pulse
                    [ Listening "127.0.0.1:1"
                    , Authenticated (ConnNo 1) testPeer
                    , Authenticated (ConnNo 2) testPeer
                    , Authenticated (ConnNo 3) otherPeer
                    , Established (ConnNo 4) Dialer
                    ]
            )
            `shouldMatchList` [testPeer, otherPeer]
    it "FR-SYN-009 keeps when it started and when it changed apart" $ do
        let
            v = syncView started now [] emptyPulse
        (syncStartedAt v, syncChangedAt v) `shouldBe` (started, now)

    describe "estimateUnsynced" $ do
        let
            tx n = Id (UUID.fromWords64 0x0194d0aa5b1e7c3d (0x9e2f1a2b3c4d5e6f + n))
            local = [tx 0, tx 1]
        it "FR-SYN-009 is exact zero only when every known manifest is the same set" $ do
            estimateUnsynced 2 local True [Just (ManifestSummary [tx 1] 2)]
                `shouldBe` (Just 0, 0)
            estimateUnsynced 2 local True [] `shouldBe` (Just 0, 0)
        it "FR-SYN-009 stays unknown without an organization or a manifest" $ do
            estimateUnsynced 2 local False [] `shouldBe` (Nothing, 0)
            estimateUnsynced 2 local True [Nothing] `shouldBe` (Nothing, 0)
            estimateUnsynced 2 local True [Just (ManifestSummary [tx 1] 2), Nothing]
                `shouldBe` (Nothing, 0)
        it "FR-SYN-009 gives a lower bound from count differences and missing tips" $ do
            estimateUnsynced 2 local True [Just (ManifestSummary [tx 9] 5)]
                `shouldBe` (Nothing, 3)
            estimateUnsynced 2 local True [Just (ManifestSummary [tx 9] 2)]
                `shouldBe` (Nothing, 1)
            estimateUnsynced 2 local True [Just (ManifestSummary [tx 0] 1)]
                `shouldBe` (Nothing, 1)
