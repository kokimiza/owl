{- | コントローラー：管理会計画面（予算予実・費用配賦・資金繰り予測）の
タブ・操作・対象の選択（期間・科目・部門・予算と版）。
-}
module Interface.Controller.Management.Budget
    ( ManagementTab (..)
    , ManagementKey (..)
    , ManagementSelection (..)
    , defaultSelection
    , nextManagementTab
    , previousManagementTab
    , cycleSelection
    )
where

import Data.List (elemIndex)
import Data.Maybe (fromMaybe, listToMaybe)

import Query.ManagementView (ManagementSelection (..), defaultSelection)


data ManagementTab = BudgetTab' | AllocationTab' | ForecastTab' | RecurringTab' | ReversalTab'
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data ManagementKey
    = ManagementNextTab
    | ManagementPreviousTab
    | ManagementPrevious
    | ManagementNext
    | ManagementPagePrevious
    | ManagementPageNext
    | ManagementPeriodNext
    | ManagementPeriodPrevious
    | ManagementAccountNext
    | ManagementAccountPrevious
    | ManagementDepartmentNext
    | ManagementDepartmentPrevious
    | ManagementEditionNext
    | ManagementBudgetNext
    | ManagementMakeDraft
    | ManagementOpenMaster
    | ManagementHelp
    | ManagementClose
    | ManagementQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


nextManagementTab :: ManagementTab -> ManagementTab
nextManagementTab tab = if tab == maxBound then minBound else succ tab


previousManagementTab :: ManagementTab -> ManagementTab
previousManagementTab tab = if tab == minBound then maxBound else pred tab


{- | 選択肢を巡回する。未選択（全件）を挟んで一巡し、
選択肢がなければ未選択のままにする。方向は正なら次、負なら前。
-}
cycleSelection :: Eq a => [a] -> Maybe a -> Int -> Maybe a
cycleSelection options current direction
    | null options = Nothing
    | otherwise =
        let
            slots = Nothing : map Just options
            index = fromMaybe 0 (elemIndex current slots)
            next = (index + signum direction) `mod` length slots
        in
            -- next は slots の範囲内なので、取り出せないときは今の選択のまま
            fromMaybe current (listToMaybe (drop next slots))
