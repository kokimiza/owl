-- | 文字で描くグラフ：メーター・スパークライン・積み上げ棒・予測区間の帯（設計書 11.5）。
module Interface.View.Retro.Chart
    ( ratioMeter
    , ratioMeterCells
    , sparkline
    , sparklineRows
    , sparklineText
    , stackedBar
    , stackedWidths
    , intervalBand
    , intervalCells
    )
where

import Brick.Types (Widget (..))
import Brick.Widgets.Core (Padding (..), hBox, padLeft, padRight, txt, vBox, withAttr)
import Data.List (sortOn, uncons)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro
import Interface.View.Theme (headingAttr, progressAttr, succeededAttr, tabAttr)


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
