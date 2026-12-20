-- | View：出力ウィザード（提出先・目的・期間・保存場所の選択と確認）。
module Interface.View.Export.Wizard
    ( drawWizard
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (txt, vBox)
import Brick.Widgets.Edit (Editor, renderEditor)

import Data.Text qualified as T

import Interface.Preferences (Theme)
import Interface.Presenter.Export.Wizard (WizardScreen (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name)
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro (cursorRow, panel, wrappedText)
import Interface.View.Theme (borderStyleFor)


drawWizard
    :: Theme -> WizardScreen -> Int -> Editor T.Text Name -> Maybe Notice -> Widget Name
drawWizard theme screen selected editor notice =
    vBox
        [ panel style (wzTitle screen) (vBox rows)
        , panel style (wzPreviewTitle screen) (vBox (map wrappedText (wzPreview screen)))
        , drawNotice notice
        , blankLine
        ]
    where
        style = borderStyleFor theme
        rows =
            [ cursorRow (index == selected) (rowWidget index row)
            | (index, row) <- zip [0 ..] (wzRows screen)
            ]
        rowWidget index row
            | index == 2 && selected == 2 =
                renderEditor (txt . T.concat) True editor
            | otherwise = txt row
