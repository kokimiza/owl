-- | 管理会計の判断の失敗（設計書 6.24）。
module Domain.Management.Error
    ( ManagementError (..)
    , TagProblem (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Ledger.JournalEntry (EntryId, JournalError)
import Domain.Management.Tags
import Domain.Master.JournalTemplate (JournalTemplateId)
import Domain.Master.Office (OfficeId)
import Domain.Period.FiscalYear (FiscalYearId)


data ManagementError
    = DuplicateDimensionId DimensionId
    | DimensionNotFound DimensionId
    | BlankDimensionName
    | DimensionAlreadyInactive DimensionId
    | DuplicateDimensionValueId DimensionId DimensionValueId
    | DimensionValueNotFound DimensionId DimensionValueId
    | BlankDimensionValueCode
    | BlankDimensionValueName
    | DuplicateDimensionValueCode DimensionId Text
    | InvalidDimensionValueDates DimensionValueId
    | DuplicateDepartmentId DepartmentId
    | DepartmentNotFound DepartmentId
    | BlankDepartmentCode
    | BlankDepartmentName
    | DuplicateDepartmentCode Text
    | DepartmentAlreadyClosed DepartmentId
    | InvalidDepartmentDates DepartmentId
    | HierarchyUnknownDepartment DepartmentId
    | HierarchyDuplicateDepartment DepartmentId
    | HierarchyCycle DepartmentId
    | HierarchyVersionExists Day
    | DuplicateRecurringId RecurringId
    | RecurringNotFound RecurringId
    | RecurringAlreadyStopped RecurringId
    | BlankRecurringDescription
    | InvalidRecurringDates
    | InvalidSchedule
    | -- | 明細に借方か貸方がない
      RecurringOneSided
    | -- | その日から適用される金額の、借方と貸方の合計が違う
      RecurringAmountsUnbalanced Day
    | RecurringLineUnknown Int
    | RecurringLineDuplicated Int
    | -- | 止めた日以後の回
      OccurrenceAfterStop Occurrence Day
    | NotOccurrenceDay Occurrence
    | OccurrenceAlreadyDrafted Occurrence EntryId
    | TemplateUnavailable JournalTemplateId
    | MissingTemplateAmount Int
    | ReassignEntryNotFound EntryId
    | ReassignEntryNotPosted EntryId
    | ReassignLineNotFound EntryId Int
    | ReassignTagsUnchanged EntryId Int
    | InvalidLineTags [TagProblem]
    | ReversalPlanMissing EntryId
    | ReversalEntryNotFound EntryId
    | ReversalEntryNotPosted EntryId
    | ReversalAlreadyWithdrawn EntryId
    | ReversalNotDue EntryId Day
    | ReversalPeriodNotOpen EntryId Day
    | ReversalAlreadyDrafted EntryId EntryId
    | DraftRejected [JournalError]
    | BlankBudgetLabel
    | BudgetFiscalYearMismatch BudgetId FiscalYearId FiscalYearId
    | DuplicateAllocationTarget LineTags
    | BlankBasisKind
    | BlankAllocationName
    | AllocationNotFound AllocationId
    | AllocationVersionNotFound AllocationId Day
    | AllocationVersionExists AllocationId Day
    | AllocationSourceNegative Integer
    | AllocationSourceNotPositive Integer
    | AllocationBasisMissing LineTags
    | AllocationBasisNegative LineTags Rational
    | AllocationBasisTotalZero
    | AllocationAlreadyDrafted AllocationId PeriodKey EntryId
    deriving stock (Data, Eq, Generic, Show)


-- | 明細の割当の問題（MG3・MG7）。転記の検証と再分類で共有する。
data TagProblem
    = OfficeProblem OfficeId
    | DepartmentProblem DepartmentId
    | DimensionValueProblem DimensionId DimensionValueId
    | -- | 消費税の記録が、それ自身と矛盾する
      TaxProblem
    deriving stock (Data, Eq, Generic, Ord, Show)
