{- | View：画面の右下に重ねる通信の表示（設計書 11.7.1）。

上が古く下が新しい行を右に揃え、最下行に状態を置く。画面の遷移を待つ間と探索検索の索引の準備の間は、
通信の行と状態の間に処理中の行を別の色で挟む。終わった処理の完了の行は、通信の行と同じ薄さの段で消えていく。上の画面は、行の全部がそのまま見える。
-}
module Interface.View.Network.Pulse
    ( drawPulse
    )
where

import Brick.AttrMap (AttrName)
import Brick.Types (Context (..), Result (..), Size (..), Widget (..), getContext, render)
import Brick.Widgets.Core
    ( Padding (..)
    , hBox
    , padLeft
    , padRight
    , textWidth
    , translateLayer
    , txt
    , vBox
    , vLimit
    , withAttr
    )
import Data.Text (Text)
import Graphics.Vty (imageHeight)

import Brick.Types qualified as Brick

import Interface.Presenter.Activity (ActivityRow (..))
import Interface.Presenter.Network.Pulse (Mood (Calm), PulsePanel (..), PulseRow (..))
import Interface.View.Name (Name)
import Interface.View.Theme (activityAttr, pulseAttr)


-- | 右下のレイヤー。最下行から @above@ 行だけ上に置く（操作の案内を隠さない）。
drawPulse :: Int -> [ActivityRow] -> PulsePanel -> Widget Name
drawPulse above activities panel = bottomRight above (vBox (map line rows))
    where
        rows =
            map pulse (panelRows panel)
                <> [ (maybe activityAttr (pulseAttr Calm) (activityFade a), activityGlyph a, activityLine a)
                   | a <- activities
                   ]
                <> [pulse (panelStatus panel)]
        pulse r = (pulseAttr (pulseMood r) (pulseFade r), pulseGlyph r, pulseText r)
        width = foldr (max . rowWidth) 0 rows
        line r@(attr, glyph, text) =
            padLeft (Pad (width - rowWidth r)) $
                withAttr attr (hBox [padRight (Pad 1) (txt glyph), txt text])


rowWidth :: (AttrName, Text, Text) -> Int
rowWidth (_, glyph, text) = textWidth glyph + 1 + textWidth text


{- | 右に揃えて、下から @above@ 行だけ上に置く。

行は画面の幅いっぱいに描く。途中の桁から始まる層を置くと、vty はそれより上の行もその桁で切り、
またがる全角文字を「…」に置き換えてしまう。
-}
bottomRight :: Int -> Widget n -> Widget n
bottomRight above w =
    Widget Greedy Greedy $ do
        c <- getContext
        result <- render (vLimit (availHeight c) (padLeft Max (padRight (Pad 1) w)))
        let
            row = max 0 (availHeight c - imageHeight (image result) - above)
        render (translateLayer (Brick.Location (0, row)) (Widget Fixed Fixed (pure result)))
