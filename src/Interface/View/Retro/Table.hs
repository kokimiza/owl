-- | 見出し付きの表。見える行だけを描く（設計書 11.5）。
module Interface.View.Retro.Table
    ( tableWidget
    , tableRows
    )
where

import Brick.Types
    ( Size (..)
    , VScrollBarOrientation (..)
    , Widget (..)
    , availHeight
    , getContext
    , render
    )
import Brick.Widgets.Core
    ( Padding (..)
    , VScrollbarRenderer (..)
    , fill
    , hBox
    , padRight
    , textWidth
    , txt
    , vBox
    , verticalScrollbarRenderer
    , withAttr
    , withVScrollBarRenderer
    , withVScrollBars
    )
import Brick.Widgets.List (list, listMoveTo, renderList)
import Data.Either (rights)
import Data.List (transpose)
import Data.Text (Text)

import Data.Sequence qualified as Seq

import Interface.Catalog.Retro
import Interface.View.Retro.Frame
import Interface.View.Retro.Text
import Interface.View.Theme (headingAttr)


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
