-- | View：財務画面。タブ・要約・表・選んだ行の詳細ペイン。
module Interface.View.Finance.FinanceList
    ( drawFinance
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (txtWrap, vBox)

import Interface.Preferences (Theme)
import Interface.Presenter.Finance.FinanceList (FinanceRow (..), FinanceScreen (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (..))
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro
    ( emptyState
    , panel
    , sectionHeading
    , tabStrip
    , tableWidget
    , wrappedText
    )
import Interface.View.Theme (borderStyleFor)


drawFinance :: Theme -> FinanceScreen -> Int -> Maybe Notice -> Widget Name
drawFinance theme screen selected notice =
    vBox
        [ sectionHeading style (financeTitle screen)
        , tabStrip (financeTabs screen)
        , txtWrap (financeSummary screen)
        , panel style (financeTitle screen) body
        , panel style (financeDetailTitle screen) detail
        , drawNotice notice
        , blankLine
        ]
    where
        style = borderStyleFor theme
        rows = financeRows screen
        body
            | null rows = emptyState (financeEmpty screen)
            | otherwise =
                tableWidget
                    FinanceList
                    [1 .. length (financeHeader screen) - 1]
                    (financeHeader screen)
                    (map financeCells rows)
                    selected
        detail = case drop selected rows of
            row : _ -> vBox (map wrappedText (financeDetail row))
            [] -> emptyState (financeEmpty screen)
