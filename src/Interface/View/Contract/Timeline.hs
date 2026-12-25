-- | View：返済の予定の画面。答え・注意・進み具合、行の一覧、選んだ行の理由を上から並べる。
module Interface.View.Contract.Timeline
    ( drawTimeline
    )
where

import Brick.Types (Widget)
import Brick.Widgets.Core (vBox, withAttr)
import Data.Text (Text)

import Interface.Preferences (Theme)
import Interface.Presenter.Contract.Timeline (TimelineRow (..), TimelineScreen (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (TimelineList))
import Interface.View.Notice (drawNotice)
import Interface.View.Retro (panel, ratioMeter, sectionHeading, tableRows, wrappedText)
import Interface.View.Theme (borderStyleFor, failedAttr, helpAttr, selectedAttr)


-- | @record@ は、選んだ行の理由の代わりに見せる記録（題と行）。
drawTimeline :: Theme -> TimelineScreen -> (Text, [Text]) -> Int -> Maybe Notice -> Widget Name
drawTimeline theme screen (detailTitle, detail) selected notice =
    vBox
        [ sectionHeading style (tlTitle screen)
        , vBox (zipWith answer [0 :: Int ..] (tlAnswers screen))
        , vBox (map (withAttr failedAttr . wrappedText) (tlWarnings screen))
        , vBox [ratioMeter label ratio value | Just (label, ratio, value) <- [tlProgress screen]]
        , withAttr helpAttr (wrappedText (tlNote screen))
        , tableRows TimelineList [2 .. 5] (tlHeader screen) (map tlCells (tlRows screen)) selected
        , panel style detailTitle (vBox (map wrappedText detail))
        , drawNotice notice
        ]
    where
        style = borderStyleFor theme
        -- 最初の行（次はいつ・いくら）を目立たせる
        answer i
            | i == 0 = withAttr selectedAttr . wrappedText
            | otherwise = wrappedText
