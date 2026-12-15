-- | View：探索検索の画面（FR-SRH-001・013）。探す言葉の欄と、その下に結果（近似であることと鮮度が先）。
module Interface.View.Search.Explore
    ( drawExplore
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (Padding (..), padRight, txt, vBox, (<+>))
import Brick.Widgets.Edit (Editor, renderEditor)
import Data.Text (Text)

import Data.Text qualified as T

import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name)
import Interface.View.Notice (blankLine, drawNotice)


-- | 欄の見出し @label@、探す言葉の欄 @editor@、結果の行 @results@。
drawExplore :: Text -> Editor Text Name -> [Text] -> Maybe Notice -> Widget Name
drawExplore label editor results notice =
    vBox
        ( [padRight (Pad 1) (txt label) <+> renderEditor (txt . T.concat) True editor, blankLine]
            <> map txt results
            <> [blankLine, drawNotice notice]
        )
