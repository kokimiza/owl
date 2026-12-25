-- | 画面の枠：パネル・札・見出し・区切り・空状態・ステータスバー・タブ・ヘルプの重ね表示（設計書 11.5）。
module Interface.View.Retro.Frame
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
    , helpOverlay
    )
where

import Brick.Types (Size (..), ViewportType (..), Widget (..), availWidth, getContext, render)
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
    , textWidth
    , txt
    , vBox
    , vLimitPercent
    , viewport
    , withAttr
    , withBorderStyle
    , (<+>)
    )
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro
import Interface.View.Retro.Text
import Interface.View.Theme
    ( badgeAttr
    , chipAttr
    , cursorAttr
    , emptyAttr
    , headingAttr
    , panelAttr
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
