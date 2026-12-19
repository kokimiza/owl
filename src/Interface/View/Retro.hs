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
    , keyChip
    , tabStrip
    , cursorRow
    , progressMeter
    , meterRatio
    , spinnerFrame
    , spinner
    , helpOverlay
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Border.Style (BorderStyle)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Core
    ( Padding (..)
    , emptyWidget
    , hBox
    , hLimitPercent
    , padLeft
    , padLeftRight
    , padRight
    , txt
    , vBox
    , vLimitPercent
    , viewport
    , withAttr
    , withBorderStyle
    , (<+>)
    )
import Brick.Widgets.ProgressBar (customProgressBar)
import Data.Text (Text)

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


-- | 最下行のステータスバー：左に操作の案内、右に状態。
statusBar :: Text -> Text -> Widget n
statusBar left right =
    withAttr statusBarAttr $
        hBox
            [ padLeftRight 1 (txt left)
            , padLeft Max (padLeftRight 1 (txt right))
            ]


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
