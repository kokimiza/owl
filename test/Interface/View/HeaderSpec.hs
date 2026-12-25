-- | 最上行：狭い端末でも、今の画面と記録の主体を崩さない。
module Interface.View.HeaderSpec (spec) where

import Brick.Widgets.Core (textWidth)
import Data.Foldable (for_)
import Test.Hspec

import Data.Text qualified as T

import Interface.Preferences (Theme (..))
import Interface.View.Header
import Support.Screen (screenLines)


spec :: Spec
spec = describe "UX-008 最上行" do
    let
        crumbs = ["owl · 帳簿", "マスタ", "契約台帳", "返済の予定"]
        subject = "owner（名乗り）"
        fitted width = fitHeader width " › " crumbs subject "0.1.0"
        drawn width =
            T.stripEnd
                (T.unlines (take 1 (screenLines (width, 3) (drawHeader Amber " › " crumbs subject "0.1.0" Nothing))))
    it "shows everything when it fits" $
        fitted 120 `shouldBe` HeaderLine crumbs subject (Just "0.1.0")
    it "leaves out the version first, then the trail farthest from here" $ do
        fitted 72 `shouldBe` HeaderLine crumbs subject Nothing
        fitted 60 `shouldBe` HeaderLine ["…", "マスタ", "契約台帳", "返済の予定"] subject Nothing
        fitted 50 `shouldBe` HeaderLine ["…", "契約台帳", "返済の予定"] subject Nothing
        fitted 31 `shouldBe` HeaderLine ["返済の予定"] subject Nothing
    it "keeps a gap between the trail and the subject" $ do
        fitted 30 `shouldBe` HeaderLine ["返済の予定"] subject Nothing
        headerSubject (fitted 29) `shouldNotBe` subject
    it "shortens the subject only when nothing else is left" $
        fitted 25 `shouldBe` HeaderLine ["返済の予定"] "owner（名…" Nothing
    it "MG17 shows the sandbox mark on its own line at every width, without shortening the first line" $
        for_ [31 .. 130] \width -> do
            let
                shown mark = screenLines (width, 3) (drawHeader Amber " › " crumbs subject "0.1.0" mark)
            take 1 (shown (Just "仮想帳簿 起点 TX-1")) `shouldBe` take 1 (shown Nothing)
            (width, T.unlines (take 1 (drop 1 (shown (Just "仮想帳簿 起点 TX-1")))))
                `shouldSatisfy` T.isInfixOf "仮想帳簿 起点 TX-1" . snd
    it "never runs past the edge, and keeps this screen and the subject whole" $
        for_ [31 .. 130] \width -> do
            let
                line = drawn width
            (width, textWidth line <= width) `shouldBe` (width, True)
            for_ ["▐ 返済の予定 ▌", subject] \part -> (width, part `T.isInfixOf` line) `shouldBe` (width, True)
