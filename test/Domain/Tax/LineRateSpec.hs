-- | 明細の税率を、取引日の規則から選ぶ（設計書 6.16.7、FR-TAX-002・FR-RUL-001）。
module Domain.Tax.LineRateSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Test.Hspec
import Test.QuickCheck

import Domain.LegalRule
import Domain.Management.Tags
import Domain.Tax.LineRateService
import Support.Rules


adopted :: IO LegalRuleState
adopted = applyEvent emptyLegalRuleState . RuleSetAdopted <$> bundledRules


input :: TaxTreatment -> LineTaxInput
input treatment = LineTaxInput treatment Nothing (Just True) Nothing


stated :: TaxTreatment -> Rational -> LineTaxInput
stated treatment rate = (input treatment) {inputRate = Just rate}


isByRule :: AppliedRate -> Bool
isByRule applied = case rateBasis applied of
    RateByRule _ -> True
    RateStated -> False


spec :: Spec
spec = describe "FR-TAX-002 FR-RUL-001 明細の税率" $ do
    rules <- runIO adopted
    food <- runIO (traverse (bundledRule "consumption-tax.rate.reduced-food") [1, 2, 3])
    lastDays <- runIO (traverse lastDay (take 2 food))
    let
        decide' = decideLineTax rules
        rateOn day treatment = fmap taxRateOf (decide' day 10000 (input treatment))
        cutStarts = fromGregorian 2027 4 1
        cutEnds = fromGregorian 2029 3 31
    it
        "switches the rate of food on the days the law sets, and keeps that of newspapers and the standard rate"
        $ do
            for_
                [ (dayBefore cutStarts, 8 / 100)
                , (cutStarts, 1 / 100)
                , (cutEnds, 1 / 100)
                , (dayAfter cutEnds, 8 / 100)
                ]
                \(day, rate) -> do
                    rateOn day ReducedFood `shouldBe` Right (Just rate)
                    rateOn day ReducedNewspaper `shouldBe` Right (Just (8 / 100))
                    rateOn day StandardRated `shouldBe` Right (Just (1 / 10))
            map firstDay (drop 1 food) `shouldBe` map dayAfter lastDays
    it "raises the standard rate on 2019-10-01, when the reduced rates begin" $ do
        let
            raised = fromGregorian 2019 10 1
        rateOn (dayBefore raised) StandardRated `shouldBe` Right (Just (8 / 100))
        rateOn raised StandardRated `shouldBe` Right (Just (1 / 10))
        rateOn (dayBefore raised) ReducedFood `shouldBe` Right Nothing
        rateOn raised ReducedFood `shouldBe` Right (Just (8 / 100))
    it "records which version of the rule gave the rate" $ do
        version <- bundledRule "consumption-tax.rate.reduced-food" 2
        fmap lineTaxRate (decide' cutStarts 10100 (input ReducedFood))
            `shouldBe` Right (Just (AppliedRate (1 / 100) (RateByRule (ruleRef version))))
    it "calculates the tax included in the amount at that rate, unless an amount is given" $ do
        let
            taxOf amount i = lineTaxAmount <$> decide' cutStarts amount i
        taxOf 10100 (input ReducedFood) `shouldBe` Right (Just 100)
        taxOf 10000 (input ReducedFood) {inputInclusive = Just False} `shouldBe` Right (Just 100)
        taxOf 10100 (input ReducedFood) {inputTaxAmount = Just 99} `shouldBe` Right (Just 99)
        taxOf 10100 (input ReducedFood) {inputTaxAmount = Just 0} `shouldBe` Right (Just 0)
        taxOf 10100 (input ReducedFood) {inputTaxAmount = Just (-1)}
            `shouldBe` Left (NegativeTaxAmount (-1))
    it "keeps a rate given for the line, such as 8% on an invoice after the cut, and says it was given" $ do
        fmap lineTaxRate (decide' cutStarts 10800 (stated ReducedFood (8 / 100)))
            `shouldBe` Right (Just (AppliedRate (8 / 100) RateStated))
        fmap lineTaxAmount (decide' cutStarts 10800 (stated ReducedFood (8 / 100)))
            `shouldBe` Right (Just 800)
        fmap lineTaxRate (decide' cutStarts 10800 (stated StandardRated (8 / 100)))
            `shouldBe` Right (Just (AppliedRate (8 / 100) RateStated))
    it "treats a given rate that is the rate of the day as the rule's" $
        fmap (fmap isByRule . lineTaxRate) (decide' cutStarts 10100 (stated ReducedFood (1 / 100)))
            `shouldBe` Right (Just True)
    it "refuses a rate no version of the category's rule has, and shows the rates there are" $ do
        decide' cutStarts 10000 (stated ReducedFood (80 / 100))
            `shouldBe` Left (RateNotInRules (80 / 100) [1 / 100, 8 / 100])
        decide' cutStarts 10000 (stated ReducedNewspaper (1 / 100))
            `shouldBe` Left (RateNotInRules (1 / 100) [8 / 100])
        decide' cutStarts 10000 (stated ReducedFood 0) `shouldBe` Left (RateNotInRules 0 [1 / 100, 8 / 100])
    it "gives no rate to a line that carries no tax, and refuses one" $
        for_ [NonTaxable, NotSubjectToTax, ExportExempt] \treatment -> do
            fmap lineTaxRate (decide' cutStarts 10000 (input treatment)) `shouldBe` Right Nothing
            fmap lineTaxAmount (decide' cutStarts 10000 (input treatment)) `shouldBe` Right (Just 0)
            decide' cutStarts 10000 (stated treatment (8 / 100)) `shouldBe` Left (RateOnUntaxed (8 / 100))
    it "does not guess a rate in a book that adopted no rules, but keeps a possible one that is given" $ do
        let
            none = decideLineTax emptyLegalRuleState cutStarts 11000
        fmap taxRateOf (none (input StandardRated)) `shouldBe` Right Nothing
        fmap lineTaxAmount (none (input StandardRated)) `shouldBe` Right Nothing
        fmap lineTaxRate (none (stated StandardRated (1 / 10)))
            `shouldBe` Right (Just (AppliedRate (1 / 10) RateStated))
        for_ [0, 1, 2, -1 / 10] \rate ->
            none (stated StandardRated rate) `shouldBe` Left (RateNotInRules rate [])
        fmap lineTaxRate (none (input NonTaxable)) `shouldBe` Right Nothing
    it "does not use a draft rule" $ do
        rule <- bundledRule "consumption-tax.rate.standard" 2
        version <- maybe (fail "version") pure (mkRuleSetVersion "test.1")
        drafts <-
            either (fail . show) pure $
                mkRuleSet version [rule {review = Draft, source = (source rule) {verifiedOn = Nothing}}]
        let
            state = applyEvent emptyLegalRuleState (RuleSetAdopted drafts)
        fmap lineTaxRate (decideLineTax state cutStarts 11000 (input StandardRated))
            `shouldBe` Right Nothing
    it "FR-JNL-015 keeps a line whose category is unknown, without a rate or a tax" $ do
        decide' cutStarts 11000 (LineTaxInput TreatmentUnconfirmed Nothing Nothing Nothing)
            `shouldBe` Right unconfirmedTax
        decide' cutStarts 11000 (stated TreatmentUnconfirmed (1 / 10))
            `shouldBe` Left (RateOnUntaxed (1 / 10))
    describe "FR-JNL-015 後から確かめた項目" $ do
        let
            today = fromGregorian 2027 5 1
            nothingNew = LineTaxRevision Nothing Nothing Nothing Nothing Nothing
            revise amount = reviseLineTax rules cutStarts today amount
        standing <-
            runIO (either (fail . show) pure (decide' (dayBefore cutStarts) 10800 (input ReducedFood)))
        it "starts from unconfirmed when nothing was recorded" $
            revise 11000 Nothing nothingNew `shouldBe` Right unconfirmedTax
        it "takes the rate of the transaction date for a category confirmed later, and derives the tax" $ do
            let
                confirmed =
                    revise
                        11000
                        (Just unconfirmedTax)
                        nothingNew {revisedTreatment = Just StandardRated, revisedInclusive = Just (Just True)}
            fmap taxRateOf confirmed `shouldBe` Right (Just (1 / 10))
            fmap lineTaxAmount confirmed `shouldBe` Right (Just 1000)
        it "FR-RUL-001 leaves the recorded rate alone when something else is confirmed" $
            fmap
                taxRateOf
                (revise 10800 (Just standing) nothingNew {revisedRegistration = Just (RegistrationAbsent today)})
                `shouldBe` Right (Just (8 / 100))
        it "derives the tax again when the rate changes, but keeps one that was written down" $ do
            let
                reduced = nothingNew {revisedRate = Just (1 / 100)}
            fmap lineTaxAmount (revise 10800 (Just standing) reduced) `shouldBe` Right (Just 107)
            fmap lineTaxAmount (revise 10800 (Just standing {lineTaxAmount = Just 799}) reduced)
                `shouldBe` Right (Just 799)
        it "leaves no rate and no tax once the line is known to carry none" $ do
            let
                exempt =
                    revise
                        10800
                        (Just standing {lineTaxAmount = Just 799})
                        nothingNew {revisedTreatment = Just NonTaxable}
            fmap lineTaxRate exempt `shouldBe` Right Nothing
            fmap lineTaxAmount exempt `shouldBe` Right (Just 0)
        it "goes back to unconfirmed when a recorded value turns out to be unsure" $
            fmap lineTaxAmount (revise 10800 (Just standing) nothingNew {revisedInclusive = Just Nothing})
                `shouldBe` Right Nothing
        it "refuses a negative tax and a day of checking that has not come" $ do
            revise 10800 (Just standing) nothingNew {revisedTaxAmount = Just (-1)}
                `shouldBe` Left (NegativeTaxAmount (-1))
            revise
                10800
                (Just standing)
                nothingNew {revisedRegistration = Just (RegistrationAbsent (dayAfter today))}
                `shouldBe` Left (CheckedInFuture (dayAfter today))
    it "gives every taxed line from 2019-10-01 on exactly one rate, and a tax within the amount" $
        checkCoverage $
            forAll ((,,) <$> someDay <*> elements [minBound .. maxBound] <*> choose (1, 10 ^ (20 :: Int))) \(day, treatment, amount) ->
                cover 20 (isTaxable treatment) "taxed" $
                    cover 10 (not (isTaxable treatment)) "untaxed" $
                        case decide' day amount (input treatment) of
                            Left e -> counterexample (show e) False
                            Right tax ->
                                (fmap isByRule (lineTaxRate tax) === (if isTaxable treatment then Just True else Nothing))
                                    .&&. property (all (\t -> 0 <= t && t < amount) (lineTaxAmount tax) || amount < 100)


someDay :: Gen Day
someDay = (`addDays` fromGregorian 2019 10 1) <$> choose (0, 6000)
