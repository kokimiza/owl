-- | 出力ウィザード：提出先・目的・期間・範囲・欠落・保存場所を確認してから書く。
module Interface.Presenter.Export.WizardSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Interface.Catalog.Language (Language (..))
import Interface.Controller.Export.Wizard
    ( ExportPeriodChoice (..)
    , ExportPurpose (..)
    , WizardState (..)
    , defaultWizard
    , scopeFor
    , wizardDocument
    )
import Interface.Presenter.Export.Wizard (WizardScreen (..), presentWizard)
import Query.Export (ExportScope (..), documentRows)
import Support.AppFixtures (Scenario (..), scenario)


spec :: Spec
spec = describe "presentWizard（出力ウィザード）" do
    it "提出先・目的・期間・範囲・欠落・保存場所を示す" do
        sc <- scenario
        let
            screen =
                presentWizard
                    Japanese
                    (fromGregorian 2027 2 15)
                    defaultWizard
                    "/tmp/owl-export.csv"
                    Nothing
                    (scState sc)
            shown = T.unlines (wzRows screen <> wzPreview screen)
        shown `shouldSatisfy` T.isInfixOf "提出先・目的"
        shown `shouldSatisfy` T.isInfixOf "対象期間"
        shown `shouldSatisfy` T.isInfixOf "保存場所"
        shown `shouldSatisfy` T.isInfixOf "/tmp/owl-export.csv"
        shown `shouldSatisfy` T.isInfixOf "平文"
        wzCanWrite screen `shouldBe` True
    it "期間の選択が集計範囲に効く" do
        let
            scope = scopeFor (fromGregorian 2027 2 15) ThisMonth
        scopeFrom scope `shouldBe` Just (fromGregorian 2027 2 1)
        scopeTo scope `shouldBe` Just (fromGregorian 2027 2 28)
        let
            lastMonth = scopeFor (fromGregorian 2027 1 31) LastMonth
        (scopeFrom lastMonth, scopeTo lastMonth)
            `shouldBe` (Just (fromGregorian 2026 12 1), Just (fromGregorian 2026 12 31))
        scopeFor (fromGregorian 2027 2 15) AllPeriod
            `shouldBe` ExportScope Nothing Nothing Nothing Nothing
    it "目的ごとに文書を作る（社内確認は仕訳、税理士は専門家資料）" do
        sc <- scenario
        let
            today = fromGregorian 2027 2 15
            internal =
                wizardDocument
                    defaultWizard {wzPurpose = ForInternal}
                    today
                    Nothing
                    (scState sc)
            advisor =
                wizardDocument
                    defaultWizard {wzPurpose = ForAdvisor}
                    today
                    Nothing
                    (scState sc)
        fmap documentRows internal `shouldBe` Right (Just 4)
        advisor `shouldSatisfy` either (const False) (maybe False (> 0) . documentRows)
