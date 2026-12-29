-- | 同期のプロセスの状態と、起動・停止の結果の表示（FR-SYN-009、設計書 9.9.1・11.6）。
module Interface.Presenter.Sync.ServiceSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Shared.Id (Id (..), Kind (KTx), displayId)
import Infrastructure.OpenBook
    ( ConflictKind (..)
    , ConflictReport (..)
    , QuarantineReason (..)
    , Quarantined (..)
    , SyncFailure (..)
    , TrialBalanceDifference (..)
    )
import Interface.Catalog.Cli.Sync (unsyncedAtLeastText, unsyncedUnknownText)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sync.Service
import Query.NetworkPulse
import Query.SyncView
import Support.Fixtures (mkId)
import Support.Store (testPeer)


view :: LinkStatus -> SyncView
view link = SyncView link (Just "127.0.0.1:4433") [testPeer] at at []
    where
        at = UTCTime (fromGregorian 2026 12 14) 3600


cleanCounts :: SyncCounts
cleanCounts = SyncCounts Nothing (Just 0) 0 0 0 (Just False) 0 (Just [])


spec :: Spec
spec = describe "Presenter.Sync.Service" $ do
    let
        report serving status =
            presentSyncReport Japanese (SyncReport serving status) (Just cleanCounts)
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
    it "FR-SYN-009 shows unknown unsynced counts as unknown, not zero, and warns" $ do
        let
            unknown = cleanCounts {countsUnsynced = Nothing}
            atLeast = cleanCounts {countsUnsynced = Nothing, countsUnsyncedAtLeast = 2}
            shown counts =
                presentSyncReport
                    Japanese
                    (SyncReport True (SavedStatus (view Online)))
                    (Just counts)
        noticeLines (outcomeNotice (shown unknown))
            `shouldContain` [unsyncedUnknownText Japanese]
        noticeLines (outcomeNotice (shown atLeast))
            `shouldContain` [unsyncedAtLeastText Japanese 2]
        map (outcomeExit . shown) [unknown, atLeast] `shouldBe` [3, 3]
        outcomeExit (presentSyncReport Japanese (SyncReport True (SavedStatus (view Online))) Nothing)
            `shouldBe` 3
    it "FR-SYN-009 warns on quarantine and conflict even when the process is not running" $ do
        let
            counts =
                SyncCounts
                    (Just (UTCTime (fromGregorian 2026 12 14) 0))
                    Nothing
                    1
                    1
                    2
                    (Just True)
                    2
                    (Just [mkId 7])
            shown = presentSyncReport Japanese (SyncReport False NoStatus) (Just counts)
        outcomeExit shown `shouldBe` 3
        text shown `shouldSatisfy` T.isInfixOf "2026-12-14T"
        text shown `shouldSatisfy` T.isInfixOf "owl sync conflicts"
    it "FR-SYN-009 9.11.5 names a record too large to send, and does not call the sync clean" $ do
        let
            shown counts = presentSyncReport Japanese (SyncReport False NoStatus) (Just counts)
            record = displayId (mkId 7 :: Id 'KTx)
        outcomeExit (shown cleanCounts) `shouldBe` 0
        for_ [Just [mkId 7], Nothing] \found ->
            outcomeExit (shown cleanCounts {countsTooLarge = found}) `shouldBe` 3
        text (shown cleanCounts {countsTooLarge = Just [mkId 7]}) `shouldSatisfy` T.isInfixOf record
    it "FR-DST-008 shows branch tips, recording devices and conflict kinds" $ do
        let
            tipA = Id testPeer
            tipB = Id (UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e71)
            report' =
                ConflictReport
                    (tipA :| [tipB])
                    [ConflictSameRecords (testPeer :| [])]
                    [(tipA, [tipA]), (tipB, [tipB])]
                    [TrialBalanceDifference (Id testPeer) "5110" "消耗品費" [(tipA, 3000), (tipB, 0)]]
            shown = presentConflicts Japanese (Just (report', [(tipA, testPeer), (tipB, testPeer)]))
        outcomeExit shown `shouldBe` 3
        text shown `shouldSatisfy` T.isInfixOf (UUID.toText testPeer)
        text shown `shouldSatisfy` T.isInfixOf "5110"
        text shown `shouldSatisfy` T.isInfixOf "3,000"
        text shown `shouldSatisfy` T.isInfixOf "owl sync resolve"
        outcomeExit (presentConflicts Japanese Nothing) `shouldBe` 0
    it "FR-SYN-005 lists quarantine reasons without contents and warns" $ do
        let
            items =
                [ Quarantined testPeer (Just testPeer) (Just AwaitingParent) Nothing
                , Quarantined
                    (UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e71)
                    Nothing
                    (Just EquivocationReason)
                    Nothing
                ]
            shown = presentQuarantine Japanese items
        outcomeExit shown `shouldBe` 3
        text shown `shouldSatisfy` T.isInfixOf (UUID.toText testPeer)
        outcomeExit (presentQuarantine Japanese []) `shouldBe` 0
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
