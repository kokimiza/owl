-- | 同期のプロセスの状態と、起動・停止の結果の表示（FR-SYN-009、設計書 9.9.1・11.6）。
module Interface.Presenter.Sync.ServiceSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (SyncFailure (..))
import Interface.Catalog.Cli.Sync (notSyncedYetText)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sync.Service
import Query.NetworkPulse
import Query.SyncView
import Support.Store (testPeer)


view :: LinkStatus -> SyncView
view link = SyncView link (Just "127.0.0.1:4433") [testPeer] at at
    where
        at = UTCTime (fromGregorian 2026 12 14) 3600


spec :: Spec
spec = describe "Presenter.Sync.Service" $ do
    let
        report serving status = presentSyncReport Japanese (SyncReport serving status)
        text = T.unlines . noticeLines . outcomeNotice
    it "FR-SYN-009 shows where it listens and which devices are authenticated" $ do
        let
            shown = report True (SavedStatus (view Online))
        outcomeExit shown `shouldBe` 0
        text shown `shouldSatisfy` T.isInfixOf "127.0.0.1:4433"
        text shown `shouldSatisfy` T.isInfixOf (UUID.toText testPeer)
    it "FR-SYN-009 says when it started and since when it has been in this state, in that order" $ do
        let
            v = (view Online) {syncStartedAt = UTCTime (fromGregorian 2026 12 13) 0}
            shown = text (report True (SavedStatus v))
            (untilStarted, rest) = T.breakOn "2026-12-13T" shown
        rest `shouldSatisfy` T.isInfixOf "2026-12-14T"
        untilStarted `shouldSatisfy` T.isInfixOf "開始"
        untilStarted `shouldNotSatisfy` T.isInfixOf "2026-12-14T"
    it "FR-SYN-009 says the records are not synchronized yet instead of showing zero pending" $
        for_ [Online, EngineAbsent] \link ->
            noticeLines (outcomeNotice (report True (SavedStatus (view link))))
                `shouldContain` [notSyncedYetText Japanese]
    it "FR-SYN-009 does not show a past state as the present one" $
        for_ [view Online, view (EngineLost EngineCrashed)] \v -> do
            let
                shown = report False (SavedStatus v)
            outcomeExit shown `shouldBe` 3
            noticeTone (outcomeNotice shown) `shouldBe` Failed
            -- 前に認証した端末・待受のアドレスを、今のことのように見せない
            text shown `shouldNotSatisfy` T.isInfixOf "127.0.0.1:4433"
            text shown `shouldNotSatisfy` T.isInfixOf (UUID.toText testPeer)
    it "FR-SYN-009 does not call anything but listening a success" $ do
        for_ [EngineAbsent, Unreachable NetworkDown, EngineLost EngineCrashed] \link ->
            outcomeExit (report True (SavedStatus (view link))) `shouldBe` 3
        outcomeExit (report True UnreadableStatus) `shouldBe` 3
        outcomeExit (report True NoStatus) `shouldBe` 3
        outcomeExit (report False UnreadableStatus) `shouldBe` 3
    it "is not a problem that it has never been started" $
        outcomeExit (report False NoStatus) `shouldBe` 0
    it "tells stopping it from finding nothing to stop" $ do
        outcomeNotice (presentSyncStop Japanese (Right True))
            `shouldNotBe` outcomeNotice (presentSyncStop Japanese (Right False))
        map (outcomeExit . presentSyncStop Japanese . Right) [True, False] `shouldBe` [0, 0]
    it "NFR-REL-005 gives every failure its own reason, as a failure of the environment" $
        for_ [English, Japanese] \lang -> do
            let
                failures =
                    [ SyncNoBook "books"
                    , AlreadyServing
                    , EngineGaveUp EngineMissing
                    , EngineGaveUp (ListenFailed AddressInUse)
                    , StartUnconfirmed
                    , StartFailed
                    , StopUnconfirmed
                    ]
                shown = map (presentSyncStart lang . Left) failures
            map outcomeExit shown `shouldBe` (4 <$ failures)
            map text shown `shouldSatisfy` \ts -> and [a /= b | (i, a) <- zip [0 :: Int ..] ts, (j, b) <- zip [0 ..] ts, i /= j]
