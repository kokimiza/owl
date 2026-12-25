{- | View：管理会計画面（設計書 6.24.5〜6.24.7）。

対象・期間・単位・定義の明示、タブ、表（金額列は右寄せ）、
選んだ行の詳細、達成率メーター（数値ラベル付き）、構成比の
積み上げ棒（凡例付き）、推移のスパークライン（軸付き）、
予測区間の帯（ゼロ線・実績付き）、注記をレトロ部品で描く。
-}
module Interface.View.Management.Budget
    ( drawManagement
    )
where

import Brick.Types (ViewportType (..), Widget)
import Brick.Widgets.Core (emptyWidget, vBox, viewport)

import Interface.Preferences (Theme)
import Interface.Presenter.Management.Budget (ManagementScreen (..))
import Interface.Presenter.Notice (Notice)
import Interface.View.Name (Name (..))
import Interface.View.Notice (blankLine, drawNotice)
import Interface.View.Retro
    ( divider
    , emptyState
    , intervalBand
    , panel
    , ratioMeter
    , sectionHeading
    , sparkline
    , stackedBar
    , tabStrip
    , tableWidget
    , wrappedText
    )
import Interface.View.Theme (borderStyleFor)


drawManagement :: Theme -> ManagementScreen -> Int -> Maybe Notice -> Widget Name
drawManagement theme screen selected notice =
    vBox
        [ tabStrip (msTabs screen)
        , vBox (map wrappedText (msContext screen))
        , panel style (msTitle screen) body
        , detailPanel
        , viewport ManagementChart Vertical chartSection
        , drawNotice notice
        , blankLine
        ]
    where
        style = borderStyleFor theme
        rows = msRows screen
        body = case msEmpty screen of
            Just empty
                | null rows -> emptyState empty
            _ ->
                tableWidget
                    ManagementList
                    [1 .. length (msHeader screen) - 1]
                    (msHeader screen)
                    rows
                    selected
        -- 示すことのない行では枠を描かない
        detailPanel = case drop selected (msDetails screen) of
            [] : _ -> emptyWidget
            _ -> panel style (msDetailTitle screen) detail
        detail = case drop selected (msDetails screen) of
            lines' : _ -> vBox (map wrappedText lines')
            [] -> case msEmpty screen of
                Just empty -> emptyState empty
                Nothing -> blankLine
        chartSection =
            vBox $
                meterSection
                    <> stackedSection
                    <> sparkSection
                    <> bandSection
                    <> notesSection
        meterSection
            | null (msMeters screen) = []
            | otherwise =
                [ divider style
                , vBox
                    [ ratioMeter label ratio valueLabel
                    | (label, ratio, valueLabel) <- msMeters screen
                    ]
                ]
        stackedSection =
            concat
                [ [divider style, sectionHeading style title, stackedBar 40 segments]
                | (title, segments) <- msStacked screen
                ]
        sparkSection = case msSpark screen of
            Nothing -> []
            Just (label, values, axisLabel) ->
                [divider style, sparkline label values axisLabel]
        bandSection
            | null (msBands screen) = []
            | otherwise =
                [ divider style
                , vBox
                    [ intervalBand label 40 scaleMin scaleMax band actual
                    | (label, scaleMin, scaleMax, band, actual) <- msBands screen
                    ]
                ]
        notesSection
            | null (msNotes screen) = []
            | otherwise =
                divider style : map wrappedText (msNotes screen)
