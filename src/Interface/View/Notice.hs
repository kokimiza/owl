-- | View の共通部分：操作の結果の知らせと、最下行の操作の案内。
module Interface.View.Notice
    ( drawNotice
    , drawFooter
    , blankLine
    , wrapLine
    )
where

import Brick.Types
    ( Location (..)
    , Size (..)
    , Widget (..)
    , availHeight
    , availWidth
    , getContext
    , render
    )
import Brick.Widgets.Core
    ( Padding (..)
    , emptyWidget
    , padTop
    , textWidth
    , translateLayer
    , txt
    , vBox
    , withAttr
    )
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Catalog.Retro (ngMark, okMark)
import Interface.Preferences (Theme)
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.View.Name (Name)
import Interface.View.Retro (statusBar, wrapLine)
import Interface.View.Theme (failedAttr, succeededAttr)


drawNotice :: Maybe Notice -> Widget Name
drawNotice = \case
    Just (Notice tone (first : rest)) ->
        withAttr (toneAttr tone) (vBox (wrapped (toneMark tone <> first) : map wrapped rest))
    _ -> blankLine
    where
        toneAttr = \case
            Succeeded -> succeededAttr
            Failed -> failedAttr
        toneMark = \case
            Succeeded -> okMark
            Failed -> ngMark


{- | 知らせの 1 行を、画面の幅で折り返す。日本語の文や選択肢の一覧のように
空白のない長い行でも、右端で切れずに全文が読めるよう、表示幅で割る。
-}
wrapped :: Text -> Widget n
wrapped line = Widget Greedy Fixed $ do
    c <- getContext
    render (vBox (map txt (wrapLine (availWidth c) line)))


{- | 操作の案内を、画面の最下行のステータスバーに置くレイヤー
（右下の通信の状態が上に重なる）。テーマの色で帯にする。
-}
drawFooter :: Theme -> Text -> Widget Name
drawFooter _theme help =
    Widget Greedy Greedy $ do
        c <- getContext
        line <- render (statusBar help mempty)
        render (translateLayer (Location (0, max 0 (availHeight c - 1))) (Widget Fixed Fixed (pure line)))


-- | 文字のない 1 行。
blankLine :: Widget n
blankLine = padTop (Pad 1) emptyWidget
