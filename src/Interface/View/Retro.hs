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
    , fitText
    , tableWidget
    , tableRows
    , wrappedText
    , wrapLine
    )
where

import Interface.View.Retro.Chart
import Interface.View.Retro.Frame
import Interface.View.Retro.Progress
import Interface.View.Retro.Table
import Interface.View.Retro.Text

