-- | 条件の変更で額が合わなくなった、利息の見越しの点検（設計書 6.34.4、7 章 CHK-SCH-01）。
module Domain.Book.OutdatedInterestSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Application.Command.Contract.AccrueInterest
import Application.Command.Contract.AgreeTerms
import Application.Command.Contract.AmendTerms
import Application.Command.Contract.RegisterContract
import Application.Command.Decision.RecordDecision (recordDecision)
import Application.Command.Env
import Application.Command.Journal.PostJournal
import Application.Command.Journal.ReverseJournal
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Contract.AccrueInterest
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.AmendTerms
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.TermsInput
import Application.Port.Decision.RecordDecision
import Application.Port.Journal.PostJournal
import Application.Port.Journal.ReverseJournal
import Application.Port.Resolve.Input
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Contract.Schedule (FinancingSide (..))
import Domain.Shared.Check (CheckStatus (..), checkFindings, checkId, checkStatus)
import Support.AppFixtures hiding (registered)
import Support.Loan


listed :: BookState -> [(CheckStatus, Int)]
listed state =
    [ (checkStatus c, length (checkFindings c))
    | c <- checkBook emptyCheckInputs state
    , checkId c == "CHK-SCH-01"
    ]


-- | 100 万円の借入（1 日 100 円の利息）と、契約の表示形式の ID。
borrowed :: IO (BookState, Text)
borrowed = do
    s <- bookCreated
    registered <- expectCommitted (registerContract (envOn 2) s (RegisterContractRequest loanContent))
    let
        shown = responseContract (committedResponse registered)
    agreed <-
        expectCommitted
            ( agreeTerms
                (envOn 3)
                (committedState registered)
                (AgreeTermsRequest shown loanTerms {tiSide = Borrowed})
            )
    pure (committedState agreed, shown)


-- | 2 月 10 日までの未払利息（10 日分、1,000 円）を記帳する。
accrue :: Word64 -> Text -> BookState -> IO (BookState, Text)
accrue n shown s = do
    made <-
        expectCommitted
            ( accrueInterest
                (envOn n)
                s
                (AccrueInterestRequest shown (fromGregorian 2027 2 10) "5201" "2013" Nothing Nothing)
            )
    let
        entry = responseAccrualEntry (committedResponse made)
    posted <-
        expectCommitted
            (postJournal (envOn (n + 1)) (committedState made) (PostJournalRequest entry [] Nothing))
    pure (committedState posted, entry)


-- | 利率を 2 倍にする。
doubled :: Word64 -> Text -> Day -> BookState -> IO BookState
doubled n shown day s =
    committedState
        <$> expectCommitted
            (amendTerms (envOn n) s (AmendTermsRequest shown day (NewRate (730 / 10000)) "利率の見直し"))


spec :: Spec
spec = describe "CHK-SCH-01 FR-SCH-005 今の条件と合わない利息の見越し" do
    it "lists interest accrued before the rate was changed for the same days" do
        (s, shown) <- borrowed
        (accrued, _) <- accrue 4 shown s
        listed accrued `shouldBe` [(Passed, 0)]
        amended <- doubled 6 shown (fromGregorian 2027 2 5) accrued
        listed amended `shouldBe` [(Warning, 1)]
    it "does not list interest that a later change leaves as it was" do
        (s, shown) <- borrowed
        (accrued, _) <- accrue 4 shown s
        amended <- doubled 6 shown (fromGregorian 2027 2 20) accrued
        listed amended `shouldBe` [(Passed, 0)]
    it "does not list interest accrued after the change" do
        (s, shown) <- borrowed
        amended <- doubled 4 shown (fromGregorian 2027 2 5) s
        (accrued, _) <- accrue 5 shown amended
        listed accrued `shouldBe` [(Passed, 0)]
    it "is cleared by reversing the entry and drafting it again" do
        (s, shown) <- borrowed
        (accrued, entry) <- accrue 4 shown s
        amended <- doubled 6 shown (fromGregorian 2027 2 5) accrued
        cancelled <-
            expectCommitted
                ( reverseJournal
                    (envOn 7)
                    amended
                    (ReverseJournalRequest entry (fromGregorian 2027 2 10) "利率の見直し" False)
                )
        listed (committedState cancelled) `shouldBe` [(NotApplicable, 0)]
        (again, _) <- accrue 8 shown (committedState cancelled)
        listed again `shouldBe` [(Passed, 0)]
    it "counts an adjustment together with the entry it adjusts" do
        (s, shown) <- borrowed
        (accrued, entry) <- accrue 4 shown s
        amended <- doubled 6 shown (fromGregorian 2027 1 31) accrued
        bought <- expectCommitted (recordTransaction (envOn 7) amended purchase)
        let
            adjusted amount =
                listed . committedState
                    <$> expectCommitted
                        ( recordDecision
                            (envOn 8)
                            (committedState bought)
                            ( RecordDecisionRequest
                                (adjusting (responseFact (committedResponse bought)) amount)
                                (Just (JournalRequest "未払利息の修正" True Nothing))
                            )
                        )
            adjusting fact amount =
                (capitalize fact) {
                    drOutcome =
                        AmendLines
                            (AdjustEntry entry)
                            ( LineRequest "5201" Debit amount Nothing Nothing Nothing Nothing Nothing []
                                :| [LineRequest "2013" Credit amount Nothing Nothing Nothing Nothing Nothing []]
                            )
                    , drEffectiveOn = fromGregorian 2027 2 20
                    , drChange = Just ChangeNone
                    }
        adjusted 600 `shouldReturn` [(Warning, 1)]
        adjusted 1000 `shouldReturn` [(Passed, 0)]
    it "does not apply to a book without accrued interest" do
        (s, _) <- borrowed
        listed s `shouldBe` [(NotApplicable, 0)]
