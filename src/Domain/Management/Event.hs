-- | 管理会計のイベント（設計書 6.24）。
module Domain.Management.Event
    ( ManagementEvent (..)
    , TagReassignment (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Ledger.JournalEntry (EntryId)
import Domain.Management.AllocationRule (AllocationVersion)
import Domain.Management.Budget (BudgetEdition)
import Domain.Management.Department (DepartmentInput)
import Domain.Management.Dimension (DimensionValue)
import Domain.Management.Hierarchy (HierarchyVersion)
import Domain.Management.Recurring (RecurringInput)
import Domain.Management.Tags
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.Money (Positive)
import Domain.Shared.Reason (Reason)


-- | 転記後の再分類（MG4）。仕訳は変えず、割当の変更だけを残す。
data TagReassignment = TagReassignment {
    tagEntry :: EntryId
    , tagLine :: Int
    , tagBefore :: LineTags
    , tagAfter :: LineTags
    , tagReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


data ManagementEvent
    = DimensionRegistered DimensionId Text
    | DimensionValueAdded DimensionId DimensionValue
    | DimensionValueChanged DimensionId DimensionValue Reason
    | DimensionDeactivated DimensionId Reason
    | DepartmentRegistered DepartmentId DepartmentInput
    | DepartmentClosed DepartmentId Day Reason
    | HierarchyVersionAdopted HierarchyVersion
    | RecurringRegistered RecurringId RecurringInput
    | RecurringAmountChanged RecurringId Day [(Int, Positive)] Reason
    | RecurringStopped RecurringId Day Reason
    | LineTagsReassigned TagReassignment
    | ReversalWithdrawn EntryId Reason
    | BudgetEditionRecorded BudgetId FiscalYearId BudgetEdition
    | AllocationVersionAdopted AllocationId AllocationVersion
    deriving stock (Data, Eq, Generic, Show)
