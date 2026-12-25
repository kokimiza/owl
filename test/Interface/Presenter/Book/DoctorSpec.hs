{- | 環境の診断の表示（@owl doctor@、UX-022）。

問題の項目に直し方が添えられ、問題でない項目には添えられず、件数と終了コードが問題の有無に合うことを検証する。
-}
module Interface.Presenter.Book.DoctorSpec (spec) where

import Data.List (unsnoc)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Hspec

import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (Failure (..), LockOwner (..), StoreError (..), StoreReason (..))
import Interface.Catalog.Cli.Doctor
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Doctor
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Support.Store (testPeer)

import Interface.Catalog.Book.Maintenance qualified as Maintenance


healthy :: [Finding]
healthy =
    [ DeviceFound testPeer
    , ComponentPresent Hushway "bin/hushway"
    , ComponentPresent Shittaka "bin/shittaka"
    , KeysFound
    , StoreSound
    , NoLockLeft
    , SyncIdle
    ]


owner :: LockOwner
owner = LockOwner 4242 testPeer (UTCTime (fromGregorian 2027 3 1) 32400)


linesOf :: [Finding] -> [T.Text]
linesOf = noticeLines . outcomeNotice . presentDoctor English


say :: DoctorText -> T.Text
say = doctorText English


spec :: Spec
spec = describe "UX-022 presentDoctor" do
    it "UX-022 reports a healthy environment with exit code 0 and no hints" do
        let
            Outcome notice code = presentDoctor English healthy
        code `shouldBe` 0
        noticeTone notice `shouldBe` Succeeded
        noticeLines notice
            `shouldBe` [ say (DeviceReady (UUID.toText testPeer))
                       , say (HushwayFound "bin/hushway")
                       , say (ShittakaFound "bin/shittaka")
                       , say KeysReadable
                       , say IntegritySound
                       , say LockFree
                       , say SyncStopped
                       , say Healthy
                       ]
        noticeLines notice `shouldNotContain` [say HushwayHint]
        noticeLines notice `shouldNotContain` [say LockHint]
    it "UX-022 adds the fix to each problem and counts the problems (exit code 1)" do
        let
            findings =
                [ DeviceFound testPeer
                , ComponentAbsent Hushway "bin/hushway"
                , ComponentPresent Shittaka "bin/shittaka"
                , StoreDamaged 2
                , LockRemains (Just owner)
                , SyncServing
                ]
            Outcome notice code = presentDoctor English findings
        code `shouldBe` 1
        noticeTone notice `shouldBe` Failed
        noticeLines notice
            `shouldContain` [say (HushwayMissing "bin/hushway"), say HushwayHint]
        noticeLines notice `shouldContain` [say (IntegrityProblems 2), say IntegrityHint]
        noticeLines notice
            `shouldContain` [say (LockLeft "4242" (UUID.toText testPeer) "2027-03-01T09:00:00Z"), say LockHint]
        noticeLines notice `shouldNotContain` [say ShittakaHint]
        lastLine notice `shouldBe` Just (say (Problems 3))
    it "UX-022 9.4.3 a suspected rollback is a problem, shown with how to check it" do
        let
            suspected = [Maintenance.RolledBack 3 5, Maintenance.SyncToCheck]
            Outcome notice code = presentDoctor English [KeysFound, StoreSuspect [suspected]]
        code `shouldBe` 1
        noticeLines notice
            `shouldContain` ( say (IntegrityWarnings 1)
                                : map (say . WarningDetail . Maintenance.maintenanceText English) suspected
                            )
    it "UX-022 a lock whose holder cannot be read is still a problem" do
        linesOf [LockRemains Nothing] `shouldContain` [say LockUnknown, say LockHint]
        isProblem (LockRemains Nothing) `shouldBe` True
    it "UX-022 an unreadable device ID skips nothing silently: it says the book checks were skipped" do
        linesOf [DeviceBroken "x/device-id"]
            `shouldContain` [say (DeviceUnreadable "x/device-id"), say DeviceHint]
    it "UX-022 a book that cannot be opened shows the cause and its fix" do
        let
            out = linesOf [BookFailed (NotSaved (StoreFailed KeyStoreUnavailableReason))]
        take 1 out `shouldBe` [say BookUnreadable]
        length out `shouldSatisfy` (> 2)
        isProblem (BookFailed Diverged) `shouldBe` True
    it "UX-022 a missing book and the sync process state are information, not problems" do
        filter isProblem [NoBookHere, SyncServing, SyncIdle, NoLockLeft, StoreSound, KeysFound]
            `shouldBe` []
        linesOf [NoBookHere, SyncIdle] `shouldBe` [say BookMissing, say SyncStopped, say Healthy]
    it "AC-049 UX-022 shows the book folder as information" do
        linesOf [BookAt "/books/shop"] `shouldBe` [say (BookLocation "/books/shop"), say Healthy]
    it "UX-022 Japanese output uses the Japanese messages" do
        noticeLines (outcomeNotice (presentDoctor Japanese [StoreDamaged 1]))
            `shouldContain` [doctorText Japanese (IntegrityProblems 1)]
    where
        lastLine = fmap snd . unsnoc . noticeLines
