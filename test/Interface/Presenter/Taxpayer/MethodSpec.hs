-- | 計算方式の表示（設計書 6.18.2・6.19.3）。
module Interface.Presenter.Taxpayer.MethodSpec (spec) where

import Data.Foldable (for_)
import Test.Hspec

import Data.Text qualified as T

import Domain.LegalRule
import Domain.Taxpayer (ConsumptionTaxMethod (..))
import Domain.Taxpayer.FoodSales (findFoodSalesMeasure)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Taxpayer.Method
import Support.Rules
import Support.TaxpayerFixtures


spec :: Spec
spec = describe "presentFoodSalesMeasure" $
    it "FR-RUL-006 shows the days covered, and the rule with its source and the day it was checked" $ do
        rules <- applyEvent emptyLegalRuleState . RuleSetAdopted <$> bundledRules
        profile <- individualProfile 2027
        let
            shown = T.unlines . presentFoodSalesMeasure Japanese . findFoodSalesMeasure rules profile
        shown GeneralTaxation `shouldBe` ""
        for_
            [ "2027-04-01"
            , "2027-12-31"
            , "consumption-tax.simplified.reduced-food"
            , "国税庁"
            , "2026-12-27"
            ]
            \part -> shown SimplifiedTaxation `shouldSatisfy` T.isInfixOf part
