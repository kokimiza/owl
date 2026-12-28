-- | 明細の消費税の項目と、未確認の表し方（FR-JNL-015、設計書 6.16.7）。
module Domain.Management.LineTaxSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec
import Test.QuickCheck

import Domain.Management.Tags
import Domain.Master.Counterparty
import Support.Fixtures (assured)


checkedOn :: Day
checkedOn = fromGregorian 2027 2 1


number :: InvoiceRegistrationNumber
number = assured (mkInvoiceRegistrationNumber "T1234567890123")


tenPercent :: Maybe AppliedRate
tenPercent = Just (AppliedRate (1 / 10) RateStated)


known :: LineTax
known = LineTax StandardRated tenPercent (Just True) Nothing (RegistrationConfirmed number checkedOn)


untaxed :: [TaxTreatment]
untaxed = [NonTaxable, NotSubjectToTax, ExportExempt]


spec :: Spec
spec = describe "FR-JNL-015 明細の消費税の項目" $ do
    describe "確かめていない項目" $ do
        it "lists nothing when every item is known" $
            unconfirmedItems known 11000 `shouldBe` []
        it "lists every item of a tax nobody has looked at" $
            unconfirmedItems unconfirmedTax 11000 `shouldBe` [minBound .. maxBound]
        it "lists the rate and the tax that depends on it, but not a tax that was written down" $ do
            unconfirmedItems known {lineTaxRate = Nothing} 11000 `shouldBe` [RateItem, AmountItem]
            unconfirmedItems known {lineTaxRate = Nothing, lineTaxAmount = Just 1000} 11000
                `shouldBe` [RateItem]
        it "lists whether the amount includes tax" $
            unconfirmedItems known {lineTaxInclusive = Nothing} 11000 `shouldBe` [InclusiveItem, AmountItem]
        it "counts a number that is only written down as unconfirmed, but not a checked absence" $ do
            unconfirmedItems known {lineTaxRegistration = RegistrationWritten number} 11000
                `shouldBe` [RegistrationItem]
            unconfirmedItems known {lineTaxRegistration = RegistrationAbsent checkedOn} 11000 `shouldBe` []
        it "asks nothing more of a line that is known to carry no tax" $
            for_ untaxed \treatment ->
                unconfirmedItems unconfirmedTax {lineTaxTreatment = treatment} 11000 `shouldBe` []
    describe "税額" $ do
        it "gives no amount while the rate or the inclusion is unconfirmed, rather than zero" $ do
            taxAmountOf known 11000 `shouldBe` Just 1000
            taxAmountOf known {lineTaxInclusive = Just False} 11000 `shouldBe` Just 1100
            taxAmountOf known {lineTaxRate = Nothing} 11000 `shouldBe` Nothing
            taxAmountOf known {lineTaxInclusive = Nothing} 11000 `shouldBe` Nothing
            taxAmountOf unconfirmedTax 11000 `shouldBe` Nothing
        it "gives zero for a line that is known to carry no tax" $
            for_ untaxed \treatment ->
                taxAmountOf unconfirmedTax {lineTaxTreatment = treatment} 11000 `shouldBe` Just 0
        it "has an amount exactly when the amount is not listed as unconfirmed" $
            checkCoverage $
                forAll someTax \tax ->
                    cover 20 (AmountItem `elem` unconfirmedItems tax 11000) "unconfirmed"
                        $ cover 20 (AmountItem `notElem` unconfirmedItems tax 11000) "known"
                        $ (AmountItem `elem` unconfirmedItems tax 11000) === (taxAmountOf tax 11000 == Nothing)
    describe "取引先のマスタにある登録" $ do
        let
            party registered on =
                (namedCounterparty "機材商事") {
                    counterpartyRegistration = registered
                    , counterpartyInvoiceCheckedOn = on
                    }
        it "takes the number as confirmed only with the day it was checked" $ do
            registrationOnFile (party (Just number) (Just checkedOn))
                `shouldBe` RegistrationConfirmed number checkedOn
            registrationOnFile (party (Just number) Nothing) `shouldBe` RegistrationWritten number
        it "does not take a missing number as a missing registration" $ do
            registrationOnFile (party Nothing Nothing) `shouldBe` RegistrationUnconfirmed
            registrationOnFile (party Nothing (Just checkedOn)) `shouldBe` RegistrationUnconfirmed
    describe "記録の矛盾" $ do
        it "accepts known, unconfirmed and untaxed records" $ do
            known `shouldSatisfy` isConsistentTax
            unconfirmedTax `shouldSatisfy` isConsistentTax
            for_ untaxed \treatment -> do
                unconfirmedTax {lineTaxTreatment = treatment} `shouldSatisfy` isConsistentTax
                unconfirmedTax {lineTaxTreatment = treatment, lineTaxAmount = Just 0}
                    `shouldSatisfy` isConsistentTax
        it "refuses a rate or a tax on a line without tax" $
            for_ untaxed \treatment -> do
                known {lineTaxTreatment = treatment} `shouldNotSatisfy` isConsistentTax
                unconfirmedTax {lineTaxTreatment = treatment, lineTaxAmount = Just 1}
                    `shouldNotSatisfy` isConsistentTax
        it "refuses a rate without a category, an impossible rate and a negative tax" $ do
            known {lineTaxTreatment = TreatmentUnconfirmed} `shouldNotSatisfy` isConsistentTax
            for_ [0, 1, -1 / 10] \rate ->
                known {lineTaxRate = Just (AppliedRate rate RateStated)} `shouldNotSatisfy` isConsistentTax
            known {lineTaxAmount = Just (-1)} `shouldNotSatisfy` isConsistentTax


someTax :: Gen LineTax
someTax =
    LineTax
        <$> elements [minBound .. maxBound]
        <*> elements [Nothing, tenPercent]
        <*> elements [Nothing, Just True, Just False]
        <*> elements [Nothing, Nothing, Just 1000]
        <*> elements [RegistrationUnconfirmed, RegistrationWritten number, RegistrationAbsent checkedOn]
