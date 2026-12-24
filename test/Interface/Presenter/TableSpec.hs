-- | 端末に出す文字の表（11.4）。
module Interface.Presenter.TableSpec (spec) where

import Test.Hspec

import Interface.Presenter.Table (renderTable)


spec :: Spec
spec = describe "11.4 文字の表" $ do
    it "aligns full-width text by its width on the terminal, and numbers to the right" $
        renderTable ["科目", "金額"] [["現金", "1,000"], ["AB", "-5"]]
            `shouldBe` [ "科目   金額"
                       , "現金  1,000"
                       , "AB       -5"
                       ]
    it "NFR-SEC-004 drops control characters of a recorded value, so it cannot drive the terminal" $
        renderTable ["A"] [["x\ESC[31my\nz"]] `shouldBe` ["A", "x[31myz"]
