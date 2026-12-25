{- | レトロなプレゼンテーション部品と動線（brick 3.1）。
部品そのものは描画で確かめにくいので、割合・回転・罫線の選択・属性の有無と、
受理キーから生成する案内にヘルプと j/k が入ることを検証する。
-}
module Interface.View.RetroSpec (spec) where

import Brick.AttrMap (attrMapLookup)
import Brick.Keybindings (bind)
import Brick.Widgets.Border.Style (ascii, unicode, unicodeBold, unicodeRounded)
import Brick.Widgets.Core (textWidth, txt, (<=>))
import Data.Foldable (for_, traverse_)
import Test.Hspec
import Test.QuickCheck (chooseInt, forAll, property)

import Data.Text qualified as T
import Graphics.Vty qualified as Vty

import Interface.Catalog.Keys (hintParts, journalKeys, masterKeys, settingsKeys)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Master.MasterList (MasterTab (..))
import Interface.Preferences (Theme (..))
import Interface.View.Retro
    ( fitHints
    , intervalCells
    , meterRatio
    , ratioMeterCells
    , sparklineRows
    , sparklineText
    , spinnerFrame
    , stackedWidths
    , tableWidget
    )
import Interface.View.Theme
    ( attributes
    , badgeAttr
    , borderStyleFor
    , panelAttr
    , progressAttr
    , selectedAttr
    , statusBarAttr
    )
import Support.Screen (screenLines)


spec :: Spec
spec = do
    describe "tableWidget（一覧の表）" do
        let
            rowsOf n = [[T.show i, "摘要" <> T.show i, T.show (i * 1000)] | i <- [1 .. n :: Int]]
            drawn size n chosen = screenLines size (tableWidget () [2] ["番号", "摘要", "金額"] (rowsOf n) chosen)
            -- 全角を 2 桁とした、語の始まる桁
            columnOf word line = textWidth (fst (T.breakOn word line))
        it "UX-008 draws the scroll bar down to the end of the list" do
            case drawn (40, 10) 100 50 of
                _ : body -> map (T.takeEnd 1 . T.stripEnd) body `shouldSatisfy` all (`elem` ["█", "│"])
                [] -> expectationFailure "nothing is drawn"
            drawn (40, 10) 3 1 `shouldSatisfy` all (not . T.isInfixOf "│")
        it "UX-008 lines the headings up with the cells, whether or not a row is chosen" do
            case drawn (40, 10) 3 1 of
                heading : first : chosen : _ -> do
                    columnOf "番号" heading `shouldBe` columnOf "1" first
                    columnOf "摘要" heading `shouldBe` columnOf "摘要" first
                    columnOf "摘要" heading `shouldBe` columnOf "摘要" chosen
                    textWidth heading `shouldBe` textWidth first
                other -> expectationFailure ("expected a heading and rows, got " <> show other)
        it "shows no scroll bar when all of the rows fit" $
            drawn (40, 10) 3 0 `shouldSatisfy` all (\line -> textWidth line < 39)
        it "leaves room for what is drawn below it, however many rows there are" $
            traverse_
                ( \n ->
                    filter
                        ("詳細" `T.isInfixOf`)
                        (screenLines (40, 10) (tableWidget () [2] ["番号", "摘要", "金額"] (rowsOf n) 0 <=> txt "詳細"))
                        `shouldSatisfy` ((== 1) . length)
                )
                [0, 3, 1000]
        it "keeps the heading and the chosen row on screen, with a scroll bar, when the rows do not fit" $
            traverse_
                ( \chosen -> do
                    let
                        shown = drawn (40, 10) 1000 chosen
                    length shown `shouldBe` 10
                    take 1 shown `shouldSatisfy` all ("番号" `T.isInfixOf`)
                    filter (("摘要" <> T.show (chosen + 1) <> " ") `T.isInfixOf`) shown `shouldSatisfy` ((== 1) . length)
                    filter ((== 40) . textWidth) shown `shouldSatisfy` (not . null)
                )
                [0, 1, 500, 998, 999]
        it "draws nothing but the heading for no rows" $
            filter (not . T.null) (drawn (40, 10) 0 0) `shouldSatisfy` ((== 1) . length)
    describe "meterRatio（処理中の進み具合）" do
        it "clamps to the 0..1 range and treats an unknown total as no progress" do
            meterRatio 0 10 `shouldBe` 0
            meterRatio 5 10 `shouldBe` 0.5
            meterRatio 10 10 `shouldBe` 1
            meterRatio 99 10 `shouldBe` 1
            meterRatio (-3) 10 `shouldBe` 0
            meterRatio 3 0 `shouldBe` 0
            meterRatio 3 (-1) `shouldBe` 0
        it "never leaves the range" $
            property $
                forAll (chooseInt (-100, 100)) $ \done ->
                    forAll (chooseInt (-100, 100)) $ \total ->
                        let
                            ratio = meterRatio done total
                        in
                            ratio >= 0 && ratio <= 1
    describe "spinnerFrame（処理中の回転）" do
        it "cycles through distinct frames and wraps, also for negative frames" do
            let
                frames = map spinnerFrame [0 .. 7]
            length frames `shouldBe` 8
            spinnerFrame 8 `shouldBe` spinnerFrame 0
            spinnerFrame (-1) `shouldBe` spinnerFrame 7
            -- 同じ記号の連続にしない（止まって見えない）
            and (zipWith (/=) frames (drop 1 frames)) `shouldBe` True
    describe "テーマごとの罫線と属性" do
        it "gives each theme its border style, ascii when colour is off" do
            borderStyleFor Phosphor `shouldBe` unicode
            borderStyleFor Amber `shouldBe` unicodeBold
            borderStyleFor Retro `shouldBe` unicodeRounded
            borderStyleFor Monochrome `shouldBe` ascii
        it "paints the selected row with each colour theme's accent" $ do
            let
                selectedBg theme =
                    Vty.attrBackColor (attrMapLookup selectedAttr (attributes theme))
            selectedBg CobaltPaper `shouldBe` Vty.SetTo (Vty.RGBColor 0x00 0x57 0xFF)
            selectedBg PinkNoir `shouldBe` Vty.SetTo (Vty.RGBColor 0xFF 0x46 0x96)
            selectedBg LemonIndigo `shouldBe` Vty.SetTo (Vty.RGBColor 0xFF 0xF2 0x75)
            selectedBg PalmSilver `shouldBe` Vty.SetTo (Vty.RGBColor 0x1F 0x6F 0x43)
            borderStyleFor CobaltPaper `shouldBe` unicode
        it "defines the retro component attributes in every theme" $
            traverse_
                ( \theme ->
                    traverse_
                        ( \attr ->
                            attrMapLookup attr (attributes theme)
                                `shouldSatisfy` (/= Vty.defAttr)
                        )
                        [badgeAttr, panelAttr, statusBarAttr, progressAttr]
                )
                [minBound .. maxBound]
    describe "動線：ヘルプと j/k" do
        it "accepts ? for help and j/k for movement on the browsing screens" do
            let
                accepted hints = concatMap fst hints
            traverse_
                (\keys -> traverse_ (\b -> accepted keys `shouldContain` [b]) [bind '?', bind 'j', bind 'k'])
                [ keyHints (journalKeys English)
                , keyHints (masterKeys English AccountsTab)
                , keyHints (settingsKeys English)
                ]
        it "UX-008 keeps the help key first, and drops whole hints that do not fit" do
            let
                hints = hintParts (keyHints (journalKeys Japanese))
            take 1 hints `shouldSatisfy` any (T.isPrefixOf "?")
            for_ [20 .. 200] \width -> do
                let
                    shown = fitHints width hints
                (width, textWidth shown <= width) `shouldBe` (width, True)
                (width, filter (`notElem` hints) (T.splitOn "   " shown)) `shouldSatisfy` (`elem` [[], ["…"]]) . snd
            fitHints 1000 hints `shouldBe` T.intercalate "   " hints
            fitHints 6 ["とても長い案内", "次"] `shouldBe` "とて…"
            fitHints 10 [] `shouldBe` ""
    describe "stackedWidths（構成比の積み上げ棒）" do
        it "割り当てた幅の合計が棒の幅に一致し、割合に比例する" do
            stackedWidths 40 [1 / 2, 3 / 10, 1 / 5] `shouldBe` [20, 12, 8]
            sum (stackedWidths 37 [1, 1, 1]) `shouldBe` 37
            stackedWidths 10 [0, 1] `shouldBe` [0, 10]
        it "合計が0・幅が0・負の構成比では棒を作らない" do
            stackedWidths 40 [0, 0] `shouldBe` [0, 0]
            stackedWidths 0 [1, 1] `shouldBe` [0, 0]
            stackedWidths 10 [-1, 1] `shouldBe` [0, 10]
            stackedWidths 10 [] `shouldBe` []
        it "正の構成比の合計が正なら幅の合計は常に棒の幅" $
            property $
                forAll (chooseInt (1, 60)) $ \width ->
                    let
                        widths = stackedWidths width [3, 1, 4, 1, 5]
                    in
                        sum widths == width && all (>= 0) widths
    describe "ratioMeterCells（達成率メーター）" do
        it "100%までは満ち具合、100%超は超過分を別に示す" do
            ratioMeterCells 20 0 `shouldBe` (0, 0)
            ratioMeterCells 20 (1 / 2) `shouldBe` (10, 0)
            ratioMeterCells 20 1 `shouldBe` (20, 0)
            ratioMeterCells 20 (3 / 2) `shouldBe` (20, 10)
            ratioMeterCells 20 (5 / 4) `shouldBe` (20, 5)
        it "負の比率と巨大な超過でも範囲を出ない" do
            ratioMeterCells 20 (-1 / 2) `shouldBe` (0, 0)
            ratioMeterCells 20 100 `shouldBe` (20, 10)
            ratioMeterCells 0 1 `shouldBe` (0, 0)
    describe "sparklineText（推移のスパークライン）" do
        it "最小値と最大値で正規化し、負値も段に表れる" do
            sparklineText [0, 5, 10] `shouldBe` "▁▅█"
            sparklineText [-10, 0, 10] `shouldBe` "▁▅█"
            T.length (sparklineText [3, 1, 4, 1, 5, 9]) `shouldBe` 6
        it "平らな系列は中間の段、空は空状態の記号" do
            sparklineText [7, 7, 7] `shouldBe` "▄▄▄"
            sparklineText [0, 0] `shouldBe` "▄▄"
            sparklineText [] `shouldBe` "· · ·"
    describe "sparklineRows（推移の面グラフ）" do
        it "各点を幅のある柱にして複数行で示し、軸に置ける" do
            let
                rows = sparklineRows [0, 5, 10]
            length rows `shouldBe` 4
            map T.length rows `shouldSatisfy` all (== 11)
            -- 最大値は最上行、最小値は最下行にだけ柱が立つ
            case rows of
                [top, _, _, bottom] -> do
                    T.index top 8 `shouldBe` '█'
                    T.index top 0 `shouldBe` ' '
                    T.index bottom 0 `shouldBe` '█'
                other -> expectationFailure ("expected 4 rows: " <> show other)
            sparklineRows [] `shouldBe` ["· · ·"]
    describe "intervalCells（予測区間の帯）" do
        it "下限・中央値・上限とゼロ線・実績の位置を示す" do
            let
                cells = intervalCells 21 (-100) 100 (-50, 0, 50) Nothing
            T.length cells `shouldBe` 21
            T.index cells 5 `shouldBe` '├'
            T.index cells 10 `shouldBe` '│'
            T.index cells 15 `shouldBe` '┤'
            -- ゼロ線は中央値と重なれば中央値を優先し、離れれば見える
            T.index (intervalCells 21 (-100) 100 (20, 50, 80) Nothing) 10
                `shouldBe` '┊'
            T.index (intervalCells 21 (-100) 100 (-50, 0, 50) (Just 25)) 12
                `shouldBe` '◆'
        it "尺度が不正・幅が0なら空状態の記号" do
            intervalCells 0 0 100 (10, 20, 30) Nothing `shouldBe` "· · ·"
            intervalCells 10 100 100 (10, 20, 30) Nothing `shouldBe` "· · ·"
            intervalCells 10 100 0 (10, 20, 30) Nothing `shouldBe` "· · ·"
