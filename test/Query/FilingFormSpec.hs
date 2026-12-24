-- | 申告に関わる書類の欄と勘定科目の対応（設計書 6.19.6、FR-RUL-007）。
module Query.FilingFormSpec (spec) where

import Data.Maybe (isJust)
import Test.Hspec

import Domain.Book.Account (AccountType (..))
import Query.FilingForm


spec :: Spec
spec = describe "FR-RUL-007 様式の欄と科目の対応" do
    it "maps an account to the printed field of the same name, with its number" do
        label BlueReturnForm Expense "通信費" `shouldBe` Just "損益計算書 ⑫ 通信費"
        label IncomeExpenseForm Expense "通信費" `shouldBe` Just "経費 ホ 通信費"
        label BlueReturnForm Asset "売掛金" `shouldBe` Just "貸借対照表 売掛金（期首 G06・期末 G30）"
    it "maps the accounts whose field is stated by the form or by its instructions" do
        label BlueReturnForm Income "雑収入" `shouldBe` Just "損益計算書 ① 売上（収入）金額（雑収入を含む）"
        label IncomeExpenseForm Income "雑収入" `shouldBe` Just "収入金額 ③ その他の収入"
        label BlueReturnForm Expense "支払利息" `shouldBe` Just "損益計算書 ㉒ 利子割引料"
    it "leaves an account without a field undecided instead of guessing" do
        -- 様式の空欄に科目を設けて記入するもの、譲渡所得になり得るもの、名前の一部だけが同じもの
        label BlueReturnForm Expense "支払手数料" `shouldBe` Nothing
        label BlueReturnForm Income "固定資産売却益" `shouldBe` Nothing
        label BlueReturnForm Liability "短期借入金" `shouldBe` Nothing
    it "does not map by the name alone when the account belongs to another section" do
        -- 貸倒引当金は繰戻額・繰入額にも同じ名前の欄があり、費用の科目からは決められない
        label BlueReturnForm Expense "貸倒引当金" `shouldBe` Nothing
        label BlueReturnForm Asset "貸倒引当金" `shouldSatisfy` isJust
        label IncomeExpenseForm Asset "現金" `shouldBe` Nothing
    it "maps an account to the breakdown statement named for it" do
        label AccountBreakdownForm Asset "売掛金" `shouldBe` Just "売掛金（未収入金）の内訳書"
        label AccountBreakdownForm Liability "買掛金" `shouldBe` Just "買掛金（未払金・未払費用）の内訳書"
        label AccountBreakdownForm Expense "通信費" `shouldBe` Nothing
    it "applies to the years of the checked forms only (2026 and later)" do
        map coversYear [2025, 2026, 2027] `shouldBe` [False, True, True]
    where
        label form kind = fmap fieldLabel . findFormField form kind
