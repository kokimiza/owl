-- | 後から確かめた、明細の消費税の項目の記録（FR-JNL-015、AC-122）。
module Application.Command.Tax.ConfirmLineTaxSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env
import Application.Command.Tax.ConfirmLineTax
import Application.Command.Transaction.RecordTransaction
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Tax.ConfirmLineTax
import Application.Port.Transaction.RecordTransaction
import Domain.Book
import Domain.Book.Account (Side (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (findPostedEntries, journalLines, lineTags)
import Domain.Management (ManagementEvent (LineTagsReassigned), TagReassignment (..), effectiveTags)
import Domain.Management.Tags
import Domain.Master.Counterparty (mkInvoiceRegistrationNumber)
import Domain.Shared.Reason (reasonToText)
import Domain.Tax.LineRateService (LineTaxInput (..))
import Query.MasterView (ChartRow (..), ChartSection (..), chartViewWithBalances)
import Support.AppFixtures
import Support.Fixtures (assured)


-- | 税区分も税率も分からないまま確定した、11,000 円の仕入。戻り値は帳簿と明細の番号。
recorded :: IO (BookState, Text)
recorded = do
    s <- rulesAdopted
    c <-
        expectCommitted . recordTransaction (envOn 2) s $
            purchase {
                rtLines =
                    (simpleLine Debit "5110" 11000) {
                        tlTax = Just (LineTaxInput TreatmentUnconfirmed Nothing Nothing Nothing)
                        }
                        :| [simpleLine Credit "2012" 11000]
                }
    pure (committedState c, responseEntry (committedResponse c) <> "/1")


nothingNew :: Text -> ConfirmLineTaxRequest
nothingNew line = ConfirmLineTaxRequest line Nothing Nothing Nothing Nothing Nothing "請求書を確かめた"


-- | 明細の、今の有効な消費税。
currentTaxes :: BookState -> [LineTax]
currentTaxes s =
    [ tax
    | entry <- findPostedEntries (bookLedger s)
    , line <- journalLines entry
    , Just tax <- [tagTax (effectiveTags (bookManagement s) entry line)]
    ]


-- | 転記したときの明細の消費税。
postedTaxes :: BookState -> [LineTax]
postedTaxes s =
    [ tax
    | entry <- findPostedEntries (bookLedger s)
    , line <- journalLines entry
    , Just tax <- [tagTax (lineTags line)]
    ]


today :: Day
today = envToday (envOn 3)


spec :: Spec
spec = describe "confirmLineTax" $ do
    it "FR-JNL-015 AC-122 posts a line whose tax nobody has looked at, and shows it as unconfirmed" $ do
        (s, _) <- recorded
        currentTaxes s `shouldBe` [unconfirmedTax]
    it "FR-JNL-015 AC-122 records what was confirmed later, with the earlier values and the reason" $ do
        (s, line) <- recorded
        c <-
            expectCommitted . confirmLineTax (envOn 3) s $
                (nothingNew line) {
                    clTreatment = Just StandardRated
                    , clInclusive = Just (Just True)
                    , clRegistration = Just (NumberRequest "T1234567890123" (Just today))
                    }
        let
            after' = committedState c
            number = assured (mkInvoiceRegistrationNumber "T1234567890123")
        responseTaxLine (committedResponse c) `shouldBe` line
        map lineTaxTreatment (currentTaxes after') `shouldBe` [StandardRated]
        map taxRateOf (currentTaxes after') `shouldBe` [Just (1 / 10)]
        map lineTaxAmount (currentTaxes after') `shouldBe` [Just 1000]
        map lineTaxRegistration (currentTaxes after') `shouldBe` [RegistrationConfirmed number today]
        map (`unconfirmedItems` 11000) (currentTaxes after') `shouldBe` [[]]
        -- 転記した明細はそのまま残る
        postedTaxes after' `shouldBe` [unconfirmedTax]
        [ (tagTax (tagBefore r), reasonToText (tagReason r))
          | ManagementEvent (LineTagsReassigned r) <- foldr (:) [] (committedEvents c)
          ]
            `shouldBe` [(Just unconfirmedTax, "請求書を確かめた")]
    it "FR-JNL-015 confirms one item at a time and leaves the others unconfirmed" $ do
        (s, line) <- recorded
        c <- expectCommitted (confirmLineTax (envOn 3) s (nothingNew line) {clTreatment = Just ReducedFood})
        map (`unconfirmedItems` 11000) (currentTaxes (committedState c))
            `shouldBe` [[InclusiveItem, AmountItem, RegistrationItem]]
        d <-
            expectCommitted . confirmLineTax (envOn 4) (committedState c) $
                (nothingNew line) {clRegistration = Just (NotRegisteredRequest today)}
        map (`unconfirmedItems` 11000) (currentTaxes (committedState d))
            `shouldBe` [[InclusiveItem, AmountItem]]
        map lineTaxTreatment (currentTaxes (committedState d)) `shouldBe` [ReducedFood]
    it "FR-JNL-015 refuses a day of checking that has not come, a malformed number and an empty reason" $ do
        (s, line) <- recorded
        requestErrors
            ( confirmLineTax
                (envOn 3)
                s
                (nothingNew line) {clRegistration = Just (NotRegisteredRequest (succ today))}
            )
            `shouldBe` [RegistrationCheckedInFuture (succ today)]
        requestErrors
            ( confirmLineTax
                (envOn 3)
                s
                (nothingNew line) {clRegistration = Just (NumberRequest "T123" Nothing), clReason = " "}
            )
            `shouldMatchList` [InvalidRegistrationNumber "T123", EmptyReason "reason"]
    it "FR-JNL-015 refuses a rate for a line that is still without a category, and an unknown line" $ do
        (s, line) <- recorded
        requestErrors (confirmLineTax (envOn 3) s (nothingNew line) {clRate = Just (1 / 10)})
            `shouldBe` [TaxRateOnUntaxed (1 / 10)]
        requestErrors
            (confirmLineTax (envOn 3) s (nothingNew (T.dropEnd 1 line <> "9")) {clRate = Just (1 / 10)})
            `shouldBe` [UnknownReference (T.dropEnd 1 line <> "9")]
    it "FR-JNL-015 refuses a tax on a line that carries none, whether recorded at first or later" $ do
        (s, line) <- recorded
        confirmLineTax (envOn 3) s (nothingNew line) {clTreatment = Just NonTaxable, clTaxAmount = Just 5}
            `shouldSatisfy` isRejected
        recordTransaction
            (envOn 3)
            s
            purchase {
                rtLines =
                    (simpleLine Debit "5110" 11000) {tlTax = Just (LineTaxInput NonTaxable Nothing Nothing (Just 5))}
                        :| [simpleLine Credit "2012" 11000]
                }
            `shouldSatisfy` isRejected
    it
        "FR-JNL-015 shows the category confirmed later as the latest one of the account, never an unconfirmed one"
        $ do
            (s, line) <- recorded
            let
                shownFor state =
                    [ chartTaxTreatment row
                    | section <- chartViewWithBalances today state
                    , row <- sectionRows section
                    , chartCode row == "5110"
                    ]
            shownFor s `shouldBe` [Nothing]
            c <- expectCommitted (confirmLineTax (envOn 3) s (nothingNew line) {clTreatment = Just ReducedFood})
            shownFor (committedState c) `shouldBe` [Just ReducedFood]
    it "refuses to record that nothing changed" $ do
        (s, line) <- recorded
        confirmLineTax (envOn 3) s (nothingNew line) `shouldSatisfy` isRejected
