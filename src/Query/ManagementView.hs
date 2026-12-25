{- | 管理会計画面の組み立て（設計書 6.24.5〜6.24.7）。

予算予実・費用配賦・資金繰り予測を、対象期間・科目・部門・
予算と版の選択で絞り込める形に帳簿状態から導出する。予測は
未消込明細・消込履歴・現金残高から入力を組み立て、モデル名・
学習期間と件数・バックテスト・採用可否・前提と警告を併せて返す。
-}
module Query.ManagementView
    ( managementOccurrences
    , managementReversals
    , ManagementSelection (..)
    , defaultSelection
    , ManagementOptions (..)
    , managementOptions
    , BudgetReport (..)
    , budgetReport
    , selectedBudget
    , allocationReports
    , ForecastReport (..)
    , ForecastBandRow (..)
    , CounterpartyEffect (..)
    , PlannedRow (..)
    , EstimateRow (..)
    , ModelReport (..)
    , ModelKind (..)
    , ForecastReportWarning (..)
    , DetailKind (..)
    , forecastReport
    , forecastReportOn
    , RecordedOn
    , recordedOn
    , ForecastSetting (..)
    , defaultForecastSetting
    , isUsableSetting
    )
where

import Query.ManagementView.Allocation
import Query.ManagementView.Budget
import Query.ManagementView.Forecast
import Query.ManagementView.Forecast.Recorded
import Query.ManagementView.ForecastReport
import Query.ManagementView.ForecastSetting
import Query.ManagementView.Selection
import Query.ManagementView.Upcoming

