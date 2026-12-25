{- | 文言：レトロな部品の装飾記号。言語によらないのでカタログの定数に置く
（プレゼンテーション層に文字列・文字リテラルを書かない、UX-019）。
-}
module Interface.Catalog.Retro
    ( badgeOpen
    , badgeClose
    , cursorMark
    , cursorBlank
    , okMark
    , ngMark
    , emptyMark
    , headingMark
    , tabOpen
    , tabClose
    , chipOpen
    , chipClose
    , spinnerFrames
    , meterFull
    , meterEmpty
    , fillChar
    , spaceText
    , blankChar
    , barLevels
    , axisMark
    , bandOpen
    , bandClose
    , fillText
    , ellipsisText
    , hintGap
    , overflowText
    , segmentGlyphs
    , zeroMark
    , actualMark
    , scrollTrough
    , meterFullText
    , meterEmptyText
    )
where

import Data.Text (Text)

import Data.Text qualified as T


badgeOpen, badgeClose, cursorMark, cursorBlank, okMark, ngMark, emptyMark :: Text
badgeOpen = "▐"
badgeClose = "▌"
cursorMark = "▸ "
cursorBlank = "  "
okMark = "◆ "
ngMark = "◇ "
emptyMark = "· · ·"


headingMark, tabOpen, tabClose, chipOpen, chipClose, spaceText :: Text
headingMark = "◆ "
tabOpen = "\x3010"
tabClose = "\x3011"
chipOpen = "["
chipClose = "]"
spaceText = " "


-- | 処理中の回転（下から満ちるブロック。レトロなメーター風）。
spinnerFrames :: [Text]
spinnerFrames = map T.singleton "▁▂▃▄▅▆▇█"


-- | 画面の地を塗る空白。
blankChar :: Char
blankChar = ' '


-- | 進み具合のメーター（'Brick.Widgets.ProgressBar.customProgressBar' の文字）。
meterFull, meterEmpty, fillChar :: Char
meterFull = '█'
meterEmpty = '░'
fillChar = '─'


-- | スクロールバーの、つまみ以外の部分。一覧の端まで続くことを示す。
scrollTrough :: Char
scrollTrough = '│'


-- | 棒グラフ・スパークラインの8段階（低い順）。
barLevels :: [Text]
barLevels = map T.singleton "▁▂▃▄▅▆▇█"


axisMark, bandOpen, bandClose :: Text
fillText :: Text
fillText = "─"


ellipsisText :: Text
ellipsisText = "…"


-- | 操作の案内どうしの間。
hintGap :: Text
hintGap = "   "


axisMark = "│"


bandOpen = "├"


bandClose = "┤"


-- | 達成率が100%を超えた分の記号（満ちた部分と見分けられる濃さ）。
overflowText :: Text
overflowText = "▓"


-- | 積み上げ棒の区画ごとの記号（色が使えなくても凡例と対応が取れる）。
segmentGlyphs :: [Text]
segmentGlyphs = map T.singleton "█▓▒░▚▞▙▟"


-- | 予測区間の帯のゼロ線と、実績の重ね描きの記号。
zeroMark, actualMark :: Text
zeroMark = "┊"
actualMark = "◆"


meterFullText, meterEmptyText :: Text
meterFullText = T.singleton meterFull
meterEmptyText = T.singleton meterEmpty
