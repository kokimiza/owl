-- | 帳簿の状態（owl status、FR-BOOK-005・UX-004・UX-005、要件定義書 17.3）。
module Query.StatusViewSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env (Committed (..))
import Application.Command.Evidence.RegisterEvidence (registerEvidence)
import Application.Command.LegalRule.AdoptRuleSet (adoptRuleSet)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.LegalRule.AdoptRuleSet (AdoptRuleSetRequest (..))
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.LegalRule (LegalRule (..), mkRuleSet, ruleSetRules, ruleSetVersion)
import Domain.LegalRule.Ref (ReviewStatus (..))
import Domain.Period.FiscalYear (PeriodLookupResult (..), PeriodStatus (..))
import Domain.Shared.DateRange (mkDateRange)
import Query.StatusView
import Support.AppFixtures
    ( Scenario (..)
    , bookCreated
    , envOn
    , evidenceRequest
    , expectCommitted
    , imported
    , proposed
    , purchase
    , ruleSet
    , scenario
    )
import Support.Fixtures (checkedNow, expectJust, expectRight)


spec :: Spec
spec = describe "AC-042 FR-BOOK-005 UX-004 UX-005 17.3 statusView" $ do
    let
        today = fromGregorian 2027 3 15
    it "names the book and the open period of today, with nothing to do in a new book" $ do
        s <- bookCreated
        let
            v = statusView Nothing today checkedNow s
        statusBookName v `shouldBe` Just "my-business"
        statusPeriod v `shouldSatisfy` \case
            InPeriod _ Open -> True
            _ -> False
        map
            ($ v)
            [ statusUnresolved
            , statusProposedDecisions
            , statusDraftJournals
            , statusMissingEvidence
            , statusOverdue
            ]
            `shouldBe` [0, 0, 0, 0, 0]
        statusNext v `shouldBe` []
    it "says when today is outside every fiscal year" $ do
        s <- bookCreated
        statusPeriod (statusView Nothing (fromGregorian 2030 1 1) checkedNow s) `shouldBe` NoFiscalYear
    it
        "UX-005 counts the posted entries dated after the day it reports on, and reports a coming period at its end"
        $ do
            sc <- scenario
            let
                earlier = statusView Nothing (fromGregorian 2026 12 25) checkedNow (scState sc)
                coming = mkDateRange (fromGregorian 2027 1 1) (fromGregorian 2027 12 31)
            statusAsOf earlier `shouldBe` fromGregorian 2026 12 25
            statusLater earlier `shouldBe` 2
            (statusPayables earlier, statusReceivables earlier) `shouldBe` (0, 0)
            range <- expectJust "a period" coming
            let
                whole = statusView (Just range) (fromGregorian 2026 12 25) checkedNow (scState sc)
            (statusAsOf whole, statusLater whole) `shouldBe` (fromGregorian 2027 12 31, 0)
    it "counts posted journals without evidence and asks to attach it" $ do
        sc <- scenario
        let
            v = statusView Nothing today checkedNow (scState sc)
        statusMissingEvidence v `shouldBe` 2
        statusNext v `shouldContain` [AttachEvidence]
        statusNext v `shouldNotContain` [PostDrafts]
    it "counts draft journals and asks to post them first" $ do
        s <- bookCreated
        c <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        let
            v = statusView Nothing today checkedNow (committedState c)
        statusDraftJournals v `shouldBe` 1
        statusMissingEvidence v `shouldBe` 0
        statusNext v `shouldBe` [PostDrafts]
    it "orders the next actions by urgency" $ do
        s <- bookCreated
        drafted <- expectCommitted (recordTransaction (envOn 2) s purchase {rtPost = False})
        posted <- expectCommitted (recordTransaction (envOn 3) (committedState drafted) purchase)
        statusNext (statusView Nothing today checkedNow (committedState posted))
            `shouldBe` [PostDrafts, AttachEvidence]
    it "counts unresolved observations and asks to match them" $ do
        (s, observations) <- imported
        let
            v = statusView Nothing today checkedNow s
        statusObservations v `shouldBe` length observations
        statusUnresolved v `shouldBe` length observations
        statusNext v `shouldContain` [ResolveObservations]
    it "counts proposed decisions and asks to confirm them" $ do
        (s, _, _) <- proposed
        statusProposedDecisions (statusView Nothing today checkedNow s) `shouldBe` 1
        statusNext (statusView Nothing today checkedNow s) `shouldContain` [ConfirmDecisions]
    it "counts electronic-transaction evidence that is not yet assessed as compliant" $ do
        s <- bookCreated
        c <- expectCommitted (registerEvidence (envOn 2) s (evidenceRequest 'a'))
        let
            v = statusView Nothing today checkedNow (committedState c)
        statusElectronic v `shouldBe` 1
        statusPreservationOpen v `shouldBe` 1
        statusNext v `shouldContain` [ReviewPreservation]
    it "counts adopted rules that are still drafts, not the checked ones" $ do
        s <- bookCreated
        let
            checked = ruleSet "test-2027.1" 1 0.2
        drafts <-
            expectRight
                "a draft set"
                (mkRuleSet (ruleSetVersion checked) [r {review = Draft} | r <- ruleSetRules checked])
        withChecked <- expectCommitted (adoptRuleSet (envOn 2) s (AdoptRuleSetRequest checked))
        statusDraftRules (statusView Nothing today checkedNow (committedState withChecked)) `shouldBe` 0
        withDraft <- expectCommitted (adoptRuleSet (envOn 2) s (AdoptRuleSetRequest drafts))
        statusDraftRules (statusView Nothing today checkedNow (committedState withDraft)) `shouldBe` 1
        statusNext (statusView Nothing today checkedNow (committedState withDraft))
            `shouldContain` [ReviewDraftRules]
