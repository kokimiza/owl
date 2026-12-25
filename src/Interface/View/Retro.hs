{- | View の共通部分：レトロおしゃれな再利用部品（brick 3.1）。

テーマごとの罫線（'Interface.View.Theme.borderStyleFor'：unicode・unicodeBold・
unicodeRounded・ascii）と属性を使い、バッジ・パネル・見出し・区切り・空状態・
ステータスバー・キー表示・タブ・カーソル行・進み具合のメーター・スピナーを
画面間でそろえる。文言と装飾記号はカタログから受け取り、ここには書かない
（UX-019）。端末が狭くても・色が使えなくても（Monochrome は ascii 罫線と
太さ・反転だけ）壊れない形にする。
-}
module Interface.View.Retro
    ( panel
    , badge
    , sectionHeading
    , divider
    , emptyState
    , statusBar
    , fitHints
    , keyChip
    , tabStrip
    , cursorRow
    , progressMeter
    , meterRatio
    , spinnerFrame
    , spinner
    , helpOverlay
    , ratioMeter
    , ratioMeterCells
    , sparkline
    , sparklineRows
    , sparklineText
    , stackedBar
    , stackedWidths
    , intervalBand
    , intervalCells
    , dataTable
    , fitText
    , tableWidget
    , tableRows
    , wrappedText
    , wrapLine
    )
where

import Brick.Types
    ( Size (..)
    , VScrollBarOrientation (..)
    , ViewportType (..)
    , Widget (..)
    , availHeight
    , availWidth
    , getContext
    , render
    )
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Border.Style (BorderStyle)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Core
    ( Padding (..)
    , VScrollbarRenderer (..)
    , emptyWidget
    , fill
    , hBox
    , hLimitPercent
    , padLeft
    , padLeftRight
    , padRight
    , textWidth
    , txt
    , vBox
    , vLimitPercent
    , verticalScrollbarRenderer
    , viewport
    , withAttr
    , withBorderStyle
    , withVScrollBarRenderer
    , withVScrollBars
    , (<+>)
    )
import Brick.Widgets.List (list, listMoveTo, renderList)
import Brick.Widgets.ProgressBar (customProgressBar)
import Brick.Widgets.Table
    ( alignRight
    , columnBorders
    , renderTable
    , rowBorders
    , surroundingBorder
    , table
    )
import Data.Either (rights)
import Data.List (sortOn, transpose, uncons)
import Data.Text (Text)

import Data.Sequence qualified as Seq
import Data.Text qualified as T

import Interface.Catalog.Retro
import Interface.View.Theme
    ( badgeAttr
    , chipAttr
    , cursorAttr
    , emptyAttr
    , headingAttr
    , panelAttr
    , progressAttr
    , selectedAttr
    , statusBarAttr
    , succeededAttr
    , tabAttr
    )


-- | 罫線で囲んだパネル。題はバッジにして上辺に置く。
panel :: BorderStyle -> Text -> Widget n -> Widget n
panel style title body =
    withBorderStyle style
        $ withAttr panelAttr
        $ borderWithLabel (badge title) body


-- | 小さな札（画面名・版・状態など）。
badge :: Text -> Widget n
badge label =
    withAttr badgeAttr $
        hBox [txt badgeOpen, padLeftRight 1 (txt label), txt badgeClose]


-- | 区画の見出し：記号と題の右を罫線で埋める。
sectionHeading :: BorderStyle -> Text -> Widget n
sectionHeading style title =
    withAttr headingAttr $
        hBox
            [ txt headingMark
            , padRight (Pad 1) (txt title)
            , withBorderStyle style hBorder
            ]


-- | 横の区切り線（テーマの罫線で引く）。
divider :: BorderStyle -> Widget n
divider style = withAttr panelAttr (withBorderStyle style hBorder)


-- | 何もないときの表示。空白の画面に見せない。
emptyState :: Text -> Widget n
emptyState message =
    withAttr emptyAttr $
        vBox
            [ txt emptyMark
            , txt message <+> padRight Max emptyWidget
            ]


-- | 最下行のステータスバー：操作の案内を、幅に収まる分だけ並べる。
statusBar :: [Text] -> Widget n
statusBar hints = Widget Greedy Fixed $ do
    c <- getContext
    render
        $ withAttr statusBarAttr
        $ padLeftRight 1 (padRight Max (txt (fitHints (availWidth c - 2) hints)))


{- | 案内を、先頭から幅に収まる分だけつなぐ。残りがあれば省略記号で示す。
案内の途中では切らない（キーと説明の片方だけを見せない）。
-}
fitHints :: Int -> [Text] -> Text
fitHints width hints
    | textWidth whole <= width = whole
    | otherwise = case takeWhile ((<= width) . textWidth) (map cut [1 .. length hints - 1]) of
        [] -> T.stripEnd (fitText width False whole)
        fitting -> foldl' (\_ x -> x) whole fitting
    where
        whole = T.intercalate hintGap hints
        cut n = T.intercalate hintGap (take n hints <> [ellipsisText])


-- | キーの札と説明（ヘルプ画面で使う）。
keyChip :: Text -> Text -> Widget n
keyChip key description =
    hBox
        [ withAttr chipAttr (hBox [txt chipOpen, padLeftRight 1 (txt key), txt chipClose])
        , padLeft (Pad 1) (txt description)
        ]


-- | タブの並び。選んだタブは括弧と反転で示す。
tabStrip :: [(Text, Bool)] -> Widget n
tabStrip tabs = hBox (map tab tabs)
    where
        tab (name, chosen)
            | chosen =
                withAttr selectedAttr $
                    hBox [txt tabOpen, padLeftRight 1 (txt name), txt tabClose]
            | otherwise = withAttr tabAttr (padLeftRight 2 (txt name))


-- | 選んだ行にカーソルの記号を付け、選んでいない行と幅をそろえる。
cursorRow :: Bool -> Widget n -> Widget n
cursorRow chosen body
    | chosen = hBox [withAttr cursorAttr (txt cursorMark), withAttr selectedAttr body]
    | otherwise = hBox [txt cursorBlank, body]


{- | 進み具合のメーター（brick の ProgressBar をレトロな文字で）。
全体が分からなければ進んでいないものとして示し、終わったことにはしない。
-}
progressMeter :: Text -> Int -> Int -> Widget n
progressMeter label done total =
    hBox
        [ padRight (Pad 1) (txt label)
        , withAttr progressAttr $
            customProgressBar meterFull meterEmpty Nothing (meterRatio done total)
        ]


-- | 割合を 0..1 に収める。全体が 0 以下なら 0（不明を完了にしない）。
meterRatio :: Int -> Int -> Float
meterRatio done total
    | total <= 0 = 0
    | otherwise = max 0 (min 1 (fromIntegral done / fromIntegral total))


-- | 処理中のコマ。負のコマでも回る。
spinnerFrame :: Int -> Text
spinnerFrame frame = case drop (frame `mod` length spinnerFrames) spinnerFrames of
    glyph : _ -> glyph
    [] -> emptyMark


spinner :: Int -> Widget n
spinner = withAttr progressAttr . txt . spinnerFrame


{- | ヘルプの重ね表示：画面ごとのキー案内を札で並べる。
狭い端末では割合で収め、送って読めるようにする。
-}
helpOverlay
    :: (Ord n, Show n)
    => BorderStyle
    -> Text
    -> [(Text, [(Text, Text)])]
    -> Text
    -> Text
    -> n
    -> Widget n
helpOverlay style title sections closeKeys closeHint name =
    centerLayer
        $ hLimitPercent 90
        $ vLimitPercent 90
        $ panel style title
        $ viewport name Vertical
        $ vBox
            ( concatMap section sections
                <> [divider style, keyChip closeKeys closeHint]
            )
    where
        section (name', entries) =
            sectionHeading style name' : map (uncurry keyChip) entries


{- | 比率のメーター（予算達成率・配賦割合など）。

棒は100%で満ち、100%を超える分は超過の記号で右へ伸ばす（上限あり）。
数値ラベル（達成率%・金額など）は呼び出し側が必ず添える。負の比率は
満ち具合0として示し、数値はラベルで読む。
-}
ratioMeter :: Text -> Rational -> Text -> Widget n
ratioMeter label ratio valueLabel =
    hBox
        [ padRight (Pad 1) (txt label)
        , withAttr progressAttr (txt bar)
        , padLeft (Pad 1) (txt valueLabel)
        ]
    where
        width = 20
        (filled, overflow) = ratioMeterCells width ratio
        bar =
            T.replicate filled meterFullText
                <> T.replicate (width - filled) meterEmptyText
                <> T.replicate overflow overflowText


{- | メーターの満ち具合と超過分のマス数。

満ち具合は @0..width@、超過分は100%を超えた割合に比例し
@width `div` 2@ を上限とする。負の比率・幅0ではどちらも0。
-}
ratioMeterCells :: Int -> Rational -> (Int, Int)
ratioMeterCells width ratio
    | width <= 0 = (0, 0)
    | ratio <= 0 = (0, 0)
    | ratio <= 1 = (round (ratio * fromIntegral width), 0)
    | otherwise =
        ( width
        , min (width `div` 2) (max 1 (round ((ratio - 1) * fromIntegral width)))
        )


{- | 値の推移のスパークライン。題（対象・期間・単位）と軸の説明
（最小・最大・期間など）を必ず添えて描く。
-}
sparkline :: Text -> [Double] -> Text -> Widget n
sparkline label values axisLabel =
    vBox
        ( txt label
            : [withAttr progressAttr (txt row) | row <- sparklineRows values]
                <> [txt axisLabel]
        )


{- | 値の並びを、幅のある柱の面グラフ（4行）にする。

1点1文字のスパークラインは12点でも12桁しかなく潰れて読めないため、
各点を3桁幅の柱にし、高さを4段で示す。最小値でも最下段に柱が立ち、
平らな系列は中間の高さにそろう。空は空状態の記号1行。
-}
sparklineRows :: [Double] -> [Text]
sparklineRows values = case cleaned of
    [] -> [emptyMark]
    _ ->
        [ T.intercalate spaceText [column level value | value <- cleaned]
        | level <- [height, height - 1 .. 1]
        ]
    where
        cleaned = [if isNaN value then 0 else value | value <- values]
        height = 4 :: Int
        low = minimum cleaned
        high = maximum cleaned
        column level value
            | filled >= level = T.replicate 3 meterFullText
            | otherwise = T.replicate 3 spaceText
            where
                filled
                    | high <= low = height `div` 2
                    | otherwise =
                        1
                            + round
                                ( (value - low)
                                    / (high - low)
                                    * fromIntegral (height - 1)
                                )


{- | 値の並びを最小値と最大値で正規化した8段階の記号にする。

負値も段に表れる。平らな系列は中間の段、空は空状態の記号。
数値でない値（NaN）は最小値として扱う。
-}
sparklineText :: [Double] -> Text
sparklineText values = case cleaned of
    [] -> emptyMark
    _ ->
        let
            low = minimum cleaned
            high = maximum cleaned
            steps = length barLevels - 1
            step value
                | high <= low = steps `div` 2
                | otherwise = min steps (round ((value - low) / (high - low) * fromIntegral steps))
            -- 段は barLevels の範囲に収める（範囲外なら記号を出さない）
            level value = foldMap fst (uncons (drop (step value) barLevels))
        in
            foldMap level cleaned
    where
        cleaned = [if isNaN value then 0 else value | value <- values]


{- | 構成比の積み上げ横棒（配賦先の割合など）と凡例。

区画ごとに記号と属性を変え、凡例には対象名・割合・金額を含む
ラベルを呼び出し側が渡す。棒は1行の高さで、縦には伸びない。
合計が0なら空状態の記号と凡例だけを示す。
-}
stackedBar :: Int -> [(Text, Rational)] -> Widget n
stackedBar width segments =
    vBox (barLine : legendLines)
    where
        widths = stackedWidths width (map snd segments)
        glyphs = cycle segmentGlyphs
        attrs = cycle [progressAttr, headingAttr, succeededAttr, tabAttr]
        barLine
            | sum widths <= 0 = txt emptyMark
            | otherwise =
                hBox
                    [ withAttr attr (txt (T.replicate segmentWidth glyph))
                    | (segmentWidth, glyph, attr) <- zip3 widths glyphs attrs
                    , segmentWidth > 0
                    ]
        legendLines =
            [ hBox
                [ withAttr attr (txt glyph)
                , padLeft (Pad 1) (txt label)
                ]
            | ((label, _), glyph, attr) <- zip3 segments glyphs attrs
            ]


{- | 構成比を棒の幅へ割り当てる（最大剰余法）。

正の構成比の合計が正で幅が正なら、割り当てた幅の合計は棒の幅に
一致する。負の構成比は0として扱う。
-}
stackedWidths :: Int -> [Rational] -> [Int]
stackedWidths width shares
    | width <= 0 || total <= 0 = map (const 0) shares
    | otherwise =
        let
            exacts =
                [ fromIntegral width * max 0 share / total
                | share <- shares
                ]
            floors' = map floor exacts
            remainder = width - sum floors'
            ranked =
                sortOn
                    (\(i, exact) -> (negate (exact - fromInteger (floor exact)), i))
                    (zip [0 :: Int ..] exacts)
            bonus = [i | (i, _) <- take remainder ranked]
        in
            [ f + (if i `elem` bonus then 1 else 0)
            | (i, f) <- zip [0 :: Int ..] floors'
            ]
    where
        total = sum (map (max 0) shares)


{- | 予測区間の帯。題（対象・対象年月・単位・区間水準）・尺度の説明は
呼び出し側が添え、ここでは下限から上限までの帯・中央値・ゼロ線・
実績の重ね描きを1行で示す。
-}
intervalBand
    :: Text
    -> Int
    -> Double
    -> Double
    -> (Double, Double, Double)
    -> Maybe Double
    -> Widget n
intervalBand label width scaleMin scaleMax band actual =
    hBox
        [ padRight (Pad 1) (txt label)
        , withAttr
            progressAttr
            (txt (intervalCells width scaleMin scaleMax band actual))
        ]


{- | 予測区間の帯のマス列。

全体の範囲（scaleMin..scaleMax）に対する相対位置で、下限・上限・
中央値・ゼロ線（範囲に0を含むとき）・実績を置く。重なったときは
中央値、実績、ゼロ線、帯の端の順に優先する。尺度が不正・幅が
0以下なら空状態の記号。
-}
intervalCells
    :: Int -> Double -> Double -> (Double, Double, Double) -> Maybe Double -> Text
intervalCells width scaleMin scaleMax (lower, median, upper) actual
    | width <= 0 || scaleMax <= scaleMin = emptyMark
    | otherwise = foldMap cell [0 .. width - 1]
    where
        position value =
            max
                0
                ( min
                    (width - 1)
                    ( round
                        ( (value - scaleMin)
                            / (scaleMax - scaleMin)
                            * fromIntegral (width - 1)
                        )
                    )
                )
        start = position lower
        end = position upper
        middle = position median
        zeroAt
            | scaleMin < 0 && 0 < scaleMax = Just (position 0)
            | otherwise = Nothing
        actualAt = position <$> actual
        cell i
            | i == middle = axisMark
            | Just i == actualAt = actualMark
            | Just i == zeroAt = zeroMark
            | i == start = bandOpen
            | i == end = bandClose
            | start < i && i < end = fillText
            | otherwise = spaceText


{- | 金額列を右寄せする表（brick の Table）。
右寄せする列の番号（0始まり）と、見出し・行のセルを受け取る。
行のセル数は見出しにそろえる。
-}
dataTable :: [Int] -> [Text] -> [[Text]] -> Widget n
dataTable rightAlignedColumns header rows =
    renderTable
        ( foldr
            alignRight
            ( surroundingBorder False
                . rowBorders False
                . columnBorders False
                $ table (headingRow : map bodyRow rows)
            )
            rightAlignedColumns
        )
    where
        columns = length header
        headingRow =
            take columns (map (withAttr headingAttr . padRight (Pad 2) . txt) header <> repeat (txt mempty))
        bodyRow cells =
            take columns (map (padRight (Pad 2) . txt) cells <> repeat (txt mempty))


{- | 表示幅（全角は 2 桁）で切り詰め、不足分を空白で埋める。
全角文字の途中で切らない。切り詰めたときは省略記号を付ける。
-}
fitText :: Int -> Bool -> Text -> Text
fitText width rightAligned value
    | width <= 0 = mempty
    | textWidth value <= width = pad value
    | otherwise = pad truncated
    where
        room = max 0 (width - textWidth ellipsisText)
        truncated = takeWidth room value <> ellipsisText
        takeWidth _ rest
            | T.null rest = mempty
        takeWidth remaining rest = case T.uncons rest of
            Nothing -> mempty
            Just (ch, rest')
                | textWidth (T.singleton ch) <= remaining ->
                    T.singleton ch <> takeWidth (remaining - textWidth (T.singleton ch)) rest'
                | otherwise -> mempty
        pad text =
            let
                spaces = T.replicate (max 0 (width - textWidth text)) spaceText
            in
                if rightAligned then spaces <> text else text <> spaces


{- | 見出し付きの表。列幅は見出しとセルの表示幅から決め（上限つき）、選んだ行が見える位置まで送る。
金額列は右寄せする。

画面に見える行だけを描く（全部の行を描くと、行を一つ動かすたびに件数に比例して待たせる）。
収まらないときだけ、全体のどこにいるかをスクロールバーで示す。
-}
tableWidget :: (Ord n, Show n) => n -> [Int] -> [Text] -> [[Text]] -> Int -> Widget n
tableWidget name rightAligned header = tableRows name rightAligned header . map Right


-- | 列に分けない文（'Left'）を挟める表。文は列幅の計算に入れない。
tableRows :: (Ord n, Show n) => n -> [Int] -> [Text] -> [Either Text [Text]] -> Int -> Widget n
tableRows name rightAligned header rows selected =
    vBox
        [ withAttr headingAttr (hBox [txt cursorBlank, rowWidget header])
        , Widget Greedy Greedy $ do
            c <- getContext
            render $
                (if length rows > availHeight c then withVScrollBarRenderer trough . withVScrollBars OnRight else id)
                    (renderList cursorRowOf True listed)
        ]
    where
        trough = verticalScrollbarRenderer {renderVScrollbarTrough = fill scrollTrough}
        cursorRowOf chosen = cursorRow chosen . either txt rowWidget
        listed = listMoveTo selected (list name (Seq.fromList rows) 1)
        widths =
            [ min 30 (maximum (textWidth h : [textWidth cell | cell <- column]))
            | (h, column) <- zip columns (columnsOf (rights rows) <> repeat [])
            ]
        columns = header <> replicate (maximum (0 : map length (rights rows)) - length header) mempty
        columnsOf = transpose
        rowWidget cells =
            hBox
                [ padRight (Pad 2) (txt (fitText width (i `elem` rightAligned) cell))
                | (i, width, cell) <- zip3 [0 ..] widths (cells <> repeat mempty)
                ]


-- | 画面の幅で折り返す文（全角幅で割る）。
wrappedText :: Text -> Widget n
wrappedText line = Widget Greedy Fixed $ do
    c <- getContext
    render (vBox (map txt (wrapLine (availWidth c) line)))


-- | 表示幅 @width@ で行を割る（全角は 2 桁）。幅が 1 以下なら割らない。
wrapLine :: Int -> Text -> [Text]
wrapLine width line
    | width <= 1 = [line]
    | otherwise = go 0 [] line
    where
        go _ acc rest
            | T.null rest = [T.pack (reverse acc)]
        go used acc rest = case T.uncons rest of
            Nothing -> [T.pack (reverse acc)]
            Just (ch, rest')
                | used > 0 && used + charWidth > width ->
                    T.pack (reverse acc) : go 0 [] rest
                | otherwise -> go (used + charWidth) (ch : acc) rest'
                where
                    charWidth = textWidth (T.singleton ch)
