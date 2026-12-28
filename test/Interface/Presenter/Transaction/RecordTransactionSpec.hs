-- | プレゼンター：単純な取引の一括記録の応答（要件 7.1, UX-006）。
module Interface.Presenter.Transaction.RecordTransactionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Port.Transaction.RecordTransaction
import Domain.Book.Account (Side (..))
import Domain.Management.Tags (TaxTreatment (..))
import Domain.Tax.LineRateService (LineTaxInput (..))
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Transaction.RecordTransaction
import Support.AppFixtures (bookCreated, mentions, purchase, rulesAdopted, simpleLine)


spec :: Spec
spec = do
    presentRecordedSpec
    confirmationSpec


presentRecordedSpec :: Spec
presentRecordedSpec = describe "presentRecorded" $ do
    it "UX-006 names the fact, decision and entry recorded separately by short ids" $ do
        let
            notice = presentRecorded English (RecordTransactionResponse "EVT-1" "DEC-2" "JE-3" True)
        noticeTone notice `shouldBe` Succeeded
        all (`mentions` notice) ["EVT-1", "DEC-2", "JE-3", "posted"] `shouldBe` True
    it "says a journal entry left unposted is a draft" $
        presentRecorded English (RecordTransactionResponse "EVT-1" "DEC-2" "JE-3" False)
            `shouldSatisfy` mentions "draft"


confirmationSpec :: Spec
confirmationSpec = describe "presentTransactionConfirmation" $ do
    let
        food rate date =
            purchase {
                rtDate = date
                , rtLines =
                    (simpleLine Debit "5110" 10800) {tlTax = Just (LineTaxInput ReducedFood rate (Just True) Nothing)}
                        :| [simpleLine Credit "2012" 10800]
                }
        shown state request = T.unlines (presentTransactionConfirmation Japanese state request)
        cutStarts = fromGregorian 2027 4 1
    it "FR-TAX-002 shows, before recording, the rate and the tax that will be recorded" $ do
        state <- rulesAdopted
        shown state (food Nothing (pred cutStarts)) `shouldSatisfy` T.isInfixOf "軽減（飲食料品）8% 税込 800"
        shown state (food Nothing cutStarts) `shouldSatisfy` T.isInfixOf "軽減（飲食料品）1% 税込 107"
        shown state (food (Just (8 / 100)) cutStarts) `shouldSatisfy` T.isInfixOf "軽減（飲食料品）8% 税込 800"
    it
        "FR-RUL-001 FR-JNL-015 says the rate and the tax are unconfirmed instead of showing them, while no rules are adopted"
        $ do
            state <- bookCreated
            shown state (food Nothing cutStarts) `shouldSatisfy` T.isInfixOf "軽減（飲食料品）（税率は未確認） 税込 税額は未確認"
