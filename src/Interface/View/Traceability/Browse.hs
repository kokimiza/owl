-- | View：説明の画面。根拠の行を並べ、選んだ行を示す。
module Interface.View.Traceability.Browse
    ( drawBrowse
    )
where

import Brick.Types (ViewportType (Vertical), Widget)
import Brick.Widgets.Core (vBox, viewport, visible)
import Data.Text (Text)

import Interface.Preferences (Theme)
import Interface.Presenter.Notice (Notice)
import Interface.Presenter.Traceability.Explain (ExplainRow (..))
import Interface.View.Name (Name (ExplainList))
import Interface.View.Notice (drawNotice)
import Interface.View.Retro (cursorRow, panel, wrappedText)
import Interface.View.Theme (borderStyleFor)


drawBrowse :: Theme -> Text -> [ExplainRow] -> Int -> Maybe Notice -> Widget Name
drawBrowse theme title rows selected notice =
    vBox
        [ panel (borderStyleFor theme) title (viewport ExplainList Vertical (vBox (zipWith row [0 ..] rows)))
        , drawNotice notice
        ]
    where
        row i r
            | i == selected = visible (cursorRow True (wrappedText (rowText r)))
            | otherwise = cursorRow False (wrappedText (rowText r))
