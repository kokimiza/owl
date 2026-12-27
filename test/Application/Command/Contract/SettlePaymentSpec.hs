-- | 予定の回からの仕訳の候補と、仕訳との対応付け（FR-SCH-006・007）。
module Application.Command.Contract.SettlePaymentSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Contract.AccrueInterest
import Application.Command.Contract.AgreeTerms
import Application.Command.Contract.MatchPayment
import Application.Command.Contract.RegisterContract
import Application.Command.Contract.SettlePayment
import Application.Command.Contract.UnmatchPayment
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Journal.PostJournal
import Application.Command.Journal.ReverseJournal
import Application.Port.Contract.AccrueInterest
import Application.Port.Contract.AgreeTerms
import Application.Port.Contract.MatchPayment
import Application.Port.Contract.RegisterContract
import Application.Port.Contract.SettlePayment
import Application.Port.Contract.SettlementInput
import Application.Port.Contract.TermsInput (tiSide)
import Application.Port.Contract.UnmatchPayment
import Application.Port.Journal.PostJournal
import Application.Port.Journal.ReverseJournal
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book (BookError (..), BookState, bookContracts, bookLedger)
import Domain.Contract
import Domain.Contract.Schedule
import Domain.Contract.Settlement
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (findActiveEntries, findDraftEntries)
import Domain.Ledger.JournalEntry (description)
import Support.AppFixtures hiding (registered)
import Support.Loan


withBorrowing :: IO (BookState, Text)
withBorrowing = do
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


inFull :: Text -> SettlePaymentRequest
inFull shown =
    SettlePaymentRequest
        shown
        (Installment 1)
        (fromGregorian 2027 2 28)
        "1012"
        [(Interest, "5201"), (Principal, "2021")]
        AllOwed
        Nothing


refusal :: Either AppError a -> Maybe SettlementError
refusal = \case
    Left (Rejected [BookContractError (SettlementRejected e)]) -> Just e
    _ -> Nothing


settlementsIn :: BookState -> [Settlement]
settlementsIn = foldMap contractSettlements . findAllContracts . bookContracts


spec :: Spec
spec = describe "settlePayment" $ do
    it "FR-SCH-007 records the draft and its match in one transaction, and never posts it" $ do
        (s, shown) <- withBorrowing
        made <- expectCommitted (settlePayment (envOn 4) s (inFull shown))
        [() | JournalEvent _ <- foldr (:) [] (committedEvents made)] `shouldBe` [()]
        [() | ContractEvent _ <- foldr (:) [] (committedEvents made)] `shouldBe` [()]
        map description (findDraftEntries (bookLedger (committedState made))) `shouldBe` ["運転資金の貸付"]
        findActiveEntries (bookLedger (committedState made)) `shouldBe` []
    it "PS5 makes one entry for a payment, even after it is posted, and again once it is cancelled" $ do
        (s, shown) <- withBorrowing
        made <- expectCommitted (settlePayment (envOn 4) s (inFull shown))
        let
            entry = responseSettlingEntry (committedResponse made)
            isAlreadyMade = \case
                Just (CandidateAlreadyMade (PlannedPayment (Installment 1)) _) -> True
                _ -> False
        refusal (settlePayment (envOn 5) (committedState made) (inFull shown)) `shouldSatisfy` isAlreadyMade
        posted <-
            expectCommitted (postJournal (envOn 5) (committedState made) (PostJournalRequest entry [] Nothing))
        refusal (settlePayment (envOn 6) (committedState posted) (inFull shown))
            `shouldSatisfy` isAlreadyMade
        cancelled <-
            expectCommitted
                ( reverseJournal
                    (envOn 6)
                    (committedState posted)
                    (ReverseJournalRequest entry (fromGregorian 2027 2 28) "二重の記録" False)
                )
        remade <- expectCommitted (settlePayment (envOn 7) (committedState cancelled) (inFull shown))
        length (settlementsIn (committedState remade)) `shouldBe` 2
    it "FR-SCH-006 asks for a rule the book has adopted before calling an order the legal one" $ do
        (s, shown) <- withBorrowing
        refusal (settlePayment (envOn 4) s (inFull shown) {spAmount = PartOwed 1000})
            `shouldBe` Just (NoStatutoryOrder (fromGregorian 2027 2 28))
    it "FR-SCH-006 undoes a match without touching the entry, and matches it again" $ do
        (s, shown) <- withBorrowing
        made <- expectCommitted (settlePayment (envOn 4) s (inFull shown))
        let
            entry = responseSettlingEntry (committedResponse made)
            request = MatchPaymentRequest shown (Installment 1) entry [] ContractTerms
        undone <-
            expectCommitted
                ( unmatchPayment
                    (envOn 5)
                    (committedState made)
                    (UnmatchPaymentRequest shown (Installment 1) entry "やり直し")
                )
        settlementsIn (committedState undone) `shouldBe` []
        length (findDraftEntries (bookLedger (committedState undone))) `shouldBe` 1
        again <- expectCommitted (matchPayment (envOn 6) (committedState undone) request)
        settlementsIn (committedState again) `shouldBe` settlementsIn (committedState made)
        requestErrors
            ( matchPayment
                (envOn 6)
                (committedState undone)
                request {mpParts = [(Interest, 1, 0)], mpBasis = Agreement " "}
            )
            `shouldBe` [NonPositiveAmount 0, EmptyReason "agreement"]
    it "6.34.4 drafts accrued interest once for a day" $ do
        (s, shown) <- withBorrowing
        let
            request =
                AccrueInterestRequest
                    shown
                    (fromGregorian 2027 2 10)
                    "5201"
                    "2013"
                    (Just (fromGregorian 2027 2 11))
                    (Just "未払利息")
        made <- expectCommitted (accrueInterest (envOn 4) s request)
        map description (findDraftEntries (bookLedger (committedState made))) `shouldBe` ["未払利息"]
        settlementsIn (committedState made) `shouldBe` []
        fmap (const ()) (refusal (accrueInterest (envOn 5) (committedState made) request))
            `shouldBe` Just ()
