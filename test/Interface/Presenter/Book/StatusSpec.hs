-- | プレゼンター：帳簿の状態（owl status、FR-BOOK-005・UX-004・UX-005・UX-006）。
module Interface.Presenter.Book.StatusSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Domain.Period.FiscalYear (PeriodId (..), PeriodLookupResult (..), PeriodStatus (..))
import Interface.Catalog.Cli.Status
import Interface.Catalog.Language (Language (..))
import Interface.Catalog.Network.Pulse (checkLineText)
import Interface.Presenter.Book.Status
import Query.NetworkPulse (TrustCheck (..))
import Query.StatusView (NextAction (..), StatusView (..))

import Interface.Catalog.Book.Maintenance qualified as Maintenance


quiet :: StatusView
quiet =
    StatusView
        (Just "shop")
        (InPeriod (PeriodId "2027-03") Open)
        (fromGregorian 2027 3 15)
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        0
        []
        Nothing
        []


sound :: StoreState
sound = StoreState 1 False 0 [] 0 Nothing []


spec :: Spec
spec = describe "FR-BOOK-005 UX-004 UX-005 presentStatus" $ do
    let
        say = statusText Japanese
        shown = presentStatus Japanese (const "1112 普通預金")
    it "starts with the book, the period and the currency" $
        take 3 (shown sound quiet)
            `shouldBe` [say (BookLine "shop"), say (PeriodOpen "2027-03"), say CurrencyLine]
    it "says there is nothing to do when nothing is pending" $
        shown sound quiet `shouldEndWith` [say NextHeading, say NothingToDo]
    it "lists the next actions in the order given, instead of nothing to do" $ do
        let
            lines' = shown sound quiet {statusDraftJournals = 1, statusNext = [PostDrafts, AttachEvidence]}
        lines'
            `shouldEndWith` [say NextHeading, nextActionText Japanese PostDrafts, nextActionText Japanese AttachEvidence]
        lines' `shouldNotContain` [say NothingToDo]
    it "asks to create a fiscal year when none covers today" $
        shown sound quiet {statusPeriod = NoFiscalYear} `shouldEndWith` [say NextHeading, say CreateYear]
    it "UX-005 dates the open items, and says when entries dated later are left out" $ do
        shown sound quiet `shouldContain` [say (OpenItemsHeading "2027-03-15")]
        shown sound quiet `shouldNotContain` [say (LaterEntries 0)]
        shown sound quiet {statusLater = 2} `shouldContain` [say (LaterEntries 2)]
    it "shows a closed period, divergence and integrity problems" $ do
        let
            lines' =
                shown
                    (StoreState 2 True 3 [] 2 (Just 1) [])
                    quiet {statusPeriod = InPeriod (PeriodId "2027-02") Closed}
        lines' `shouldContain` [say (PeriodClosed "2027-02")]
        lines' `shouldContain` [say Diverged, say (Problems 3)]
        lines' `shouldEndWith` [say NextHeading, say CheckIntegrity]
        shown sound quiet `shouldContain` [say Single, say Sound]
    it "FR-SYN-007 9.4.3 shows a suspected rollback instead of claiming that the store is sound" $ do
        let
            suspected = [Maintenance.RolledBack 3 5, Maintenance.SyncToCheck]
            lines' = shown sound {storeWarnings = [suspected]} quiet
        lines' `shouldContain` (say (Warnings 1) : map (Maintenance.maintenanceText Japanese) suspected)
        lines' `shouldNotContain` [say Sound]
        lines' `shouldEndWith` [say NextHeading, say CheckIntegrity]
    it "FR-EYR-036 shows a rollback notice instead of claiming that the store is sound" $ do
        let
            lines' = shown sound {storeNotices = [BehindControlFound]} quiet
        lines' `shouldContain` [checkLineText Japanese BehindControlFound]
        lines' `shouldNotContain` [say Sound]
