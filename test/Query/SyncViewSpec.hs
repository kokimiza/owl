-- | 同期のプロセスの様子（FR-SYN-009）。
module Query.SyncViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Test.Hspec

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
        syncLink (syncView started now emptyPulse) `shouldBe` EngineAbsent
        syncLink (syncView started now (pulse [Listening "127.0.0.1:1"])) `shouldBe` Online
    it "FR-SYN-009 lists an authenticated device once however many connections it has" $
        syncPeers
            ( syncView started now $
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
            v = syncView started now emptyPulse
        (syncStartedAt v, syncChangedAt v) `shouldBe` (started, now)
