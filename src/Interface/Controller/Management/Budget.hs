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

import Domain.Book.Account (AccountId)
import Domain.Management.Tags (BudgetId, DepartmentId, PeriodKey)


data ManagementTab = BudgetTab' | AllocationTab' | ForecastTab'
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
    | ManagementOpenMaster
    | ManagementHelp
    | ManagementClose
    | ManagementQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 画面で選んでいる対象。'Nothing' は絞り込まない（全件）。
data ManagementSelection = ManagementSelection {
    selPeriod :: Maybe PeriodKey
    , selAccount :: Maybe AccountId
    , selDepartment :: Maybe DepartmentId
    , selBudget :: Maybe BudgetId
    , selEdition :: Maybe Int
    }
    deriving stock (Eq, Show)


defaultSelection :: ManagementSelection
defaultSelection = ManagementSelection Nothing Nothing Nothing Nothing Nothing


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
            index = maybe 0 id (elemIndex current slots)
            next = (index + signum direction) `mod` length slots
        in
            slots !! next
