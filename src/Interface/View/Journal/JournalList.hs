-- | View：仕訳帳。見出し・要約・表・選んだ仕訳の明細ペイン。
module Interface.View.Journal.JournalList
    ( drawJournal
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (txt, vBox)

import Interface.Preferences (Theme)
import Interface.Presenter.Journal.JournalList (JournalScreen (..), RowView (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (..))
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro
    ( emptyState
    , panel
    , sectionHeading
    , tableWidget
    , wrappedText
    )
import Interface.View.Theme (borderStyleFor)


drawJournal :: Theme -> JournalScreen -> Int -> Maybe Notice -> Widget Name
drawJournal theme screen selected notice =
    vBox
        [ sectionHeading style (screenTitle screen)
        , txt (screenSummary screen)
        , panel style (screenLabel screen) body
        , panel style (screenDetailTitle screen) detail
        , drawNotice notice
        , blankLine
        ]
    where
        style = borderStyleFor theme
        rows = screenRows screen
        body
            | null rows = emptyState (screenEmpty screen)
            | otherwise =
                tableWidget JournalList [2, 4] (screenHeader screen) (map rowCells rows) selected
        detail = case drop selected rows of
            row : _ -> vBox (map wrappedText (rowDetail row))
            [] -> emptyState (screenEmpty screen)
