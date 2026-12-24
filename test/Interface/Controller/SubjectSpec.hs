module Interface.Controller.SubjectSpec (spec) where

import Test.Hspec

import Interface.Presenter.Book.Maintenance (Outcome (..))
import Support.Commands (withCommands)


spec :: Spec
spec = describe "10.3 操作の主体の指定" do
    it "FR-ACT-003 登録していない利用者を --actor に指定したら、別の主体で記録せずに拒否する" $
        withCommands \_ run -> do
            refused <- run ["label", "v1", "--actor", "Nobody"]
            outcomeExit refused `shouldBe` 1
            listed <- run ["label", "v1"]
            outcomeExit listed `shouldBe` 0
    it "FR-ACT-005 承認できる利用者がいない帳簿で --approve を指定したら、承認なしで記録せずに拒否する" $
        withCommands \_ run -> do
            refused <- run ["label", "v1", "--approve"]
            outcomeExit refused `shouldBe` 1
            -- 拒否した操作は記録されていないので、同じ名前をまだ付けられる
            accepted <- run ["label", "v1"]
            outcomeExit accepted `shouldBe` 0
