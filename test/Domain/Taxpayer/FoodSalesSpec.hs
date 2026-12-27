-- | 飲食料品の売上げの仕入税額の計算の特例（設計書 6.18.2、FR-TXP-003）。
module Domain.Taxpayer.FoodSalesSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Domain.LegalRule
import Domain.Taxpayer (ConsumptionTaxMethod (..), PeriodProfile (..))
import Domain.Taxpayer.FoodSales
import Support.Rules
import Support.TaxpayerFixtures


spec :: Spec
spec = describe "FR-TXP-003 飲食料品の売上げの特例" $ do
    rules <- runIO (applyEvent emptyLegalRuleState . RuleSetAdopted <$> bundledRules)
    let
        found profile method =
            (\m -> (ruleIdText (ruleId (measureRule m)), measureFrom m, measureUntil m))
                <$> findFoodSalesMeasure rules profile method
        simplified = "consumption-tax.simplified.reduced-food"
        specials = "consumption-tax.special.reduced-food"
        cutStarts = fromGregorian 2027 4 1
        cutEnds = fromGregorian 2029 3 31
        endOf y = fromGregorian y 12 31
    it "names the rule of the method and the days of the period it covers" $ do
        p2027 <- individualProfile 2027
        p2028 <- individualProfile 2028
        p2029 <- individualProfile 2029
        found p2027 SimplifiedTaxation `shouldBe` Just (simplified, cutStarts, endOf 2027)
        found p2027 SpecialThreeTenths `shouldBe` Just (specials, cutStarts, endOf 2027)
        found p2028 SimplifiedTaxation `shouldBe` Just (simplified, fromGregorian 2028 1 1, endOf 2028)
        found p2029 SimplifiedTaxation `shouldBe` Just (simplified, fromGregorian 2029 1 1, cutEnds)
    it "covers a two-tenths period that began before that measure ended" $ do
        p <- corporateProfile "CP" (fromGregorian 2026 9 1) (fromGregorian 2027 8 31)
        found p SpecialTwoTenths `shouldBe` Just (specials, cutStarts, fromGregorian 2027 8 31)
    it "does not reach a period that ends the day before, or begins the day after" $ do
        ended <- corporateProfile "CP" (fromGregorian 2026 4 1) (dayBefore cutStarts)
        onFirst <- corporateProfile "CP" (fromGregorian 2026 4 2) cutStarts
        onLast <- corporateProfile "CP" cutEnds (fromGregorian 2030 3 30)
        later <- corporateProfile "CP" (dayAfter cutEnds) (fromGregorian 2030 3 31)
        found ended SimplifiedTaxation `shouldBe` Nothing
        found onFirst SimplifiedTaxation `shouldBe` Just (simplified, cutStarts, cutStarts)
        found onLast SimplifiedTaxation `shouldBe` Just (simplified, cutEnds, cutEnds)
        found later SimplifiedTaxation `shouldBe` Nothing
    it "does not apply to general taxation, an exempt business, or a book without the rules" $ do
        p <- individualProfile 2028
        found p GeneralTaxation `shouldBe` Nothing
        found p {profileConsumptionTax = ExemptBusiness} SimplifiedTaxation `shouldBe` Nothing
        findFoodSalesMeasure emptyLegalRuleState p SimplifiedTaxation `shouldBe` Nothing
