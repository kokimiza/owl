{- | プレゼンター：管理会計画面（設計書 6.24.5〜6.24.7）。

予算予実・費用配賦・資金繰り予測の読み取りモデルを、対象・期間・
単位・定義を明示した表・詳細・メーター・積み上げ棒・スパークライン・
予測区間の帯の材料にする。金額は桁区切りし、比率は%で示す。
内部の量（σ・drawsなど）は詳細にだけ出す。
-}
module Interface.Presenter.Management.Budget
    ( ManagementScreen (..)
    , presentManagement
    , percentText
    , signedPercentText
    )
where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Book (BookState)
import Domain.Management.Tags (periodKeyOfDay)
import Interface.Catalog.Keys (hintParts, managementKeys)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Budget (ManagementText (..), managementText)
import Interface.Controller.Keys (keyHints)
import Interface.Controller.Management.Budget (ManagementTab (..))
import Interface.Presenter.Management.Budget.Allocation
import Interface.Presenter.Management.Budget.Forecast
import Interface.Presenter.Management.Budget.Format
import Interface.Presenter.Management.Budget.Screen
import Interface.Presenter.Management.Budget.Variance
import Interface.Presenter.Management.Recurring (OccurrencePanel (..), presentOccurrencePanel)
import Interface.Presenter.Management.Reversal (presentReversalPanel)
import Query.ManagementView


presentManagement
    :: Language
    -> Day
    -> ManagementTab
    -> ManagementSelection
    -> RecordedOn
    -> BookState
    -> ManagementScreen
presentManagement lang today tab selection recorded state =
    case tab of
        BudgetTab' -> budgetScreen lang base (budgetReport selection state)
        AllocationTab' ->
            allocationScreen
                lang
                base
                (fromMaybe (periodKeyOfDay today) (selPeriod selection))
                (allocationReports today selection state)
        ForecastTab' -> forecastScreen lang base (forecastReport today selection recorded state)
        RecurringTab' -> recurringScreen
        ReversalTab' -> reversalScreen
    where
        say = managementText lang
        options = managementOptions today state
        tabs =
            [ (say TabBudget, tab == BudgetTab')
            , (say TabAllocation, tab == AllocationTab')
            , (say TabForecast, tab == ForecastTab')
            , (say TabRecurring, tab == RecurringTab')
            , (say TabReversal, tab == ReversalTab')
            ]
        selectionLine =
            say $
                CommonSelection
                    (maybe (say CommonAllSelection) (periodText lang) (selPeriod selection))
                    (selectionName (moAccounts options) (selAccount selection))
                    (selectionName (moDepartments options) (selDepartment selection))
        selectionName :: Eq a => [(a, Text)] -> Maybe a -> Text
        selectionName choices chosen = case chosen of
            Nothing -> say CommonAllSelection
            Just value -> maybe (say CommonAllSelection) snd (find ((== value) . fst) choices)
        base =
            ManagementScreen {
                msTitle = say Title
                , msTabs = tabs
                , msContext = [selectionLine]
                , msHeader = []
                , msRows = []
                , msDetails = []
                , msEmpty = Nothing
                , msMeters = []
                , msStacked = []
                , msSpark = Nothing
                , msBands = []
                , msNotes = []
                , msHelp = hintParts (keyHints (managementKeys lang))
                , msDetailTitle = say CommonDetailTitle
                }

        -- 定期取引 ------------------------------------------------------------
        recurringScreen = panelScreen (presentOccurrencePanel lang state today (managementOccurrences today state))

        -- 期首の取崩し --------------------------------------------------------
        reversalScreen = panelScreen (presentReversalPanel lang state today (managementReversals today state))

        panelScreen panel =
            (filled base [] (opHeader panel) (opRows panel) (opDetails panel) Nothing) {
                msContext = opContext panel
                , msEmpty = if null (opRows panel) then Just (opEmpty panel) else Nothing
                , msNotes = [opNote panel]
                }
