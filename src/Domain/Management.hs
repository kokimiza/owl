{- | 管理会計（設計書 6.24、FR-MGT-001〜004）。

財務会計の正本を変えない。分類は明細の属性（'LineTags'）と、金額を変えない
再分類のイベントで表す。定期取引・逆仕訳の予定から生じる仕訳は下書きとして
作り、確定は利用者が 'Domain.Ledger.Journal.Post' で行う。このモジュールの
どの判断も @JournalPosted@ を自動では生成しない。

集約の構成子は公開しない。状態を変えられるのは 'decide' が検証して返した
'ManagementEvent' を 'applyEvent' することだけである。
-}
module Domain.Management
    ( -- * 分析軸
      Dimension
    , dimensionId
    , dimensionName
    , dimensionValues
    , dimensionStatus
    , DimensionStatus (..)
    , DimensionValue (..)

      -- * 部門と階層
    , Department
    , departmentId
    , departmentContent
    , departmentClosedOn
    , DepartmentInput (..)
    , HierarchyVersion (..)

      -- * 定期取引
    , RecurringTransaction
    , recurringId
    , recurringContent
    , recurringStatus
    , RecurringInput (..)
    , RecurringStatus (..)
    , Schedule (..)
    , DayOfMonth (..)
    , occurrences
    , isOccurrenceDay
    , occurrenceLines
    , plannedAmountOn
    , occurrenceEntries
    , unprocessedOccurrences
    , isAfterStop
    , DueDrafts (..)
    , dueOccurrences
    , dueReversals

      -- * 予算と費用配賦
    , Budget
    , budgetId
    , budgetFiscalYear
    , budgetEditions
    , BudgetEdition (..)
    , BudgetCellKey (..)
    , AllocationRule
    , allocationId
    , allocationVersions
    , AllocationVersion (..)
    , BasisKind (..)
    , AllocationPresentation (..)
    , BasisValue (..)
    , AllocationResult (..)
    , AllocationLineResult (..)
    , calculateAllocation
    , mkAllocationRule
    , earliestAllocationVersion
    , allocationVersionAt
    , allocationPostingKey
    , draftAllocation
    , allocationEntries
    , allocationSourceAmount

      -- * 状態
    , ManagementState
    , emptyManagement
    , findDimension
    , findAllDimensions
    , findDepartment
    , findAllDepartments
    , findDepartmentsKnownAs
    , findRecurring
    , findAllRecurring
    , findBudget
    , findAllBudgets
    , findAllocation
    , findAllAllocations
    , hierarchyAt
    , hierarchyVersions
    , isLeafDepartment
    , revisedParents
    , departmentAncestors
    , effectiveTags
    , inheritedTags
    , tagHistory
    , TagReassignment (..)
    , isReversalWithdrawn
    , unprocessedReversals
    , withdrawnReversals

      -- * 判断
    , ManagementContext (..)
    , ManagementCommand (..)
    , ManagementEvent (..)
    , ManagementError (..)
    , decide
    , commandOf
    , applyEvent
    , validateLineTags
    , validateLineTagsOn
    , findClosedAssignments
    , TagProblem (..)
    , draftRecurrence
    , receiveRecurrence
    , draftScheduledReversal
    , receiveScheduledReversal
    , reversalWithdrawalsFor
    , withdrawReversedPlans
    , recurrencePostingKey
    , reversalPostingKey
    )
where

import Data.Data (Data)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry (EntryId)
import Domain.Management.AllocationRule
import Domain.Management.AllocationService
import Domain.Management.Budget
import Domain.Management.Context
import Domain.Management.Department
import Domain.Management.Dimension
import Domain.Management.DueDraftService
import Domain.Management.Error
import Domain.Management.Event
import Domain.Management.Hierarchy
import Domain.Management.LineTagService
import Domain.Management.RecurrenceService
import Domain.Management.Recurring
import Domain.Management.ReversalService
import Domain.Management.Schedule
import Domain.Management.State
import Domain.Management.Tags
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.Money (Positive)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure, toEither)


data ManagementCommand
    = RegisterDimension DimensionId Text
    | AddDimensionValue DimensionId DimensionValue
    | ChangeDimensionValue DimensionId DimensionValue Reason
    | DeactivateDimension DimensionId Reason
    | RegisterDepartment DepartmentId DepartmentInput
    | CloseDepartment DepartmentId Day Reason
    | AdoptHierarchyVersion Day [(DepartmentId, Maybe DepartmentId)] Reason
    | RegisterRecurring RecurringId RecurringInput
    | ChangeRecurringAmount RecurringId Day [(Int, Positive)] Reason
    | -- | この日から発生しない
      StopRecurring RecurringId Day Reason
    | -- | 仕訳を取り消さずに、期首の取崩しの予定だけを取りやめる
      WithdrawReversal EntryId Reason
    | ReassignLineTags EntryId Int LineTags Reason
    | RecordBudgetEdition BudgetId FiscalYearId BudgetEdition
    | AdoptAllocationVersion AllocationId AllocationVersion
    deriving stock (Data, Eq, Generic, Show)


-- | コマンドを、エンティティの検証とドメインサービスに振り分ける。
decide
    :: ManagementContext
    -> ManagementCommand
    -> ManagementState
    -> Either [ManagementError] [ManagementEvent]
decide ctx command state = case command of
    RegisterDimension i name ->
        accept (DimensionRegistered i name) $
            unregistered (findDimension i state) (DuplicateDimensionId i)
                *> check (not (isBlank name)) BlankDimensionName
    AddDimensionValue i value ->
        accept (DimensionValueAdded i value) $
            onExisting (DimensionNotFound i) (findDimension i state) (validateNewValue value)
    ChangeDimensionValue i value reason ->
        accept (DimensionValueChanged i value reason) $
            onExisting (DimensionNotFound i) (findDimension i state) (validateChangedValue value)
    DeactivateDimension i reason ->
        accept (DimensionDeactivated i reason) $
            onExisting (DimensionNotFound i) (findDimension i state) validateDeactivation
    RegisterDepartment i input ->
        accept (DepartmentRegistered i input) $
            unregistered (findDepartment i state) (DuplicateDepartmentId i)
                *> validateDepartment input
                *> check
                    (departmentCode input `notElem` map (departmentCode . departmentContent) (findAllDepartments state))
                    (DuplicateDepartmentCode (departmentCode input))
    CloseDepartment i day reason ->
        accept (DepartmentClosed i day reason) $
            onExisting (DepartmentNotFound i) (findDepartment i state) (validateClosing day)
    AdoptHierarchyVersion from parents reason ->
        accept (HierarchyVersionAdopted (HierarchyVersion from (Map.fromList parents) reason)) $
            check
                (from `notElem` map hierarchyEffectiveFrom (hierarchyVersions state))
                (HierarchyVersionExists from)
                *> validateParents (\i -> not (null (findDepartment i state))) parents
    RegisterRecurring i input ->
        accept (RecurringRegistered i input) $
            unregistered (findRecurring i state) (DuplicateRecurringId i)
                *> validateRecurring ctx (createRecurring i input)
    ChangeRecurringAmount i from amounts reason ->
        accept (RecurringAmountChanged i from amounts reason) $
            onExisting
                (RecurringNotFound i)
                (findRecurring i state)
                (validateAmountChange ctx from amounts)
    StopRecurring i on reason ->
        accept (RecurringStopped i on reason) $
            onExisting (RecurringNotFound i) (findRecurring i state) validateStopping
    WithdrawReversal i reason -> pure <$> withdrawReversal ctx i reason state
    ReassignLineTags entry line tags reason ->
        pure . LineTagsReassigned <$> reassignLineTags ctx entry line tags reason state
    RecordBudgetEdition i fiscalYear edition ->
        accept (BudgetEditionRecorded i fiscalYear edition) $
            validateEdition edition *> for_ (findBudget i state) (validateBudgetYear fiscalYear)
    AdoptAllocationVersion i version ->
        accept (AllocationVersionAdopted i version) $
            validateVersion version *> for_ (findAllocation i state) (validateNewVersion version)


-- | そのイベントを生じる操作。届いた記録を判断し直すために使う。
commandOf :: ManagementEvent -> ManagementCommand
commandOf = \case
    DimensionRegistered i name -> RegisterDimension i name
    DimensionValueAdded i value -> AddDimensionValue i value
    DimensionValueChanged i value reason -> ChangeDimensionValue i value reason
    DimensionDeactivated i reason -> DeactivateDimension i reason
    DepartmentRegistered i input -> RegisterDepartment i input
    DepartmentClosed i day reason -> CloseDepartment i day reason
    HierarchyVersionAdopted version ->
        AdoptHierarchyVersion
            (hierarchyEffectiveFrom version)
            (Map.toList (hierarchyParents version))
            (hierarchyReason version)
    RecurringRegistered i input -> RegisterRecurring i input
    RecurringAmountChanged i from amounts reason -> ChangeRecurringAmount i from amounts reason
    RecurringStopped i on reason -> StopRecurring i on reason
    ReversalWithdrawn i reason -> WithdrawReversal i reason
    LineTagsReassigned (TagReassignment entry line _ after reason) -> ReassignLineTags entry line after reason
    BudgetEditionRecorded i fiscalYear edition -> RecordBudgetEdition i fiscalYear edition
    AllocationVersionAdopted i version -> AdoptAllocationVersion i version


accept
    :: ManagementEvent -> Validation [ManagementError] () -> Either [ManagementError] [ManagementEvent]
accept event validation = toEither ([event] <$ validation)


unregistered :: Maybe a -> ManagementError -> Validation [ManagementError] ()
unregistered found = check (null found)


onExisting
    :: ManagementError
    -> Maybe a
    -> (a -> Validation [ManagementError] ())
    -> Validation [ManagementError] ()
onExisting missing found validate = maybe (failure [missing]) validate found
