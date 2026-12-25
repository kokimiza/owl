-- | コントローラー：契約の内容の入力欄の読み取り（FR-CTR-001）。
module Interface.Controller.Contract.ContractFormSpec (spec) where

import Data.Text (Text)
import Test.Hspec

import Application.Port.Contract.Input (ContractContentInput (..))
import Domain.Contract (BillingCycle (..), PaymentTerms (..))
import Domain.Shared.Validation (toEither)
import Interface.Controller.Contract.ContractForm
import Interface.Controller.Form (FieldError)
import Support.AppFixtures (filled)
import Support.Fixtures (day, yen)


-- | 欄を番号で表す（登録・変更のどちらの画面とも同じ読み取りを使う）。
fields :: ContractFields Int
fields = ContractFields 0 1 2 3 4 5 6 7 8 9 10 11


paymentFrom :: [(Int, Text)] -> Either [FieldError Int] (Maybe PaymentTerms)
paymentFrom given =
    cciPayment
        <$> toEither
            ( contractContentOf
                fields
                (filled (emptyContractFieldValues fields (day 2026 4 1)) ((cfTitle fields, "事務所の賃貸借") : given))
            )


spec :: Spec
spec = describe "contractContentOf" do
    it "CT2 空けた周期と初回は、月払い・開始日とする" $
        paymentFrom [(cfAmount fields, "120,000")]
            `shouldBe` Right (Just (PaymentTerms (yen 120000) (BillingCycle 1) (day 2026 4 1)))
    it "CT2 入力した周期は、0 でも黙って 1 か月に直さない（契約の検証が拒む）" $
        paymentFrom
            [(cfAmount fields, "120000"), (cfCycleMonths fields, "0"), (cfFirstPayment fields, "2026-04-30")]
            `shouldBe` Right (Just (PaymentTerms (yen 120000) (BillingCycle 0) (day 2026 4 30)))
    it "金額がなければ支払条件を持たない" $
        paymentFrom [] `shouldBe` Right Nothing
