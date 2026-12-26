-- | 管理会計の現在の状態（設計書 6.24）。イベントの反映だけで変わる。
module Domain.Management.State
    ( ManagementState
    , emptyManagement
    , applyEvent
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
    , effectiveTags
    , tagHistory
    , isReversalWithdrawn
    , withdrawnReversals
    )
where

import Control.Monad (join)
import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Ledger.JournalEntry (EntryId, JournalEntry, JournalLine, entryId, lineNo, lineTags)
import Domain.Management.AllocationRule
import Domain.Management.Budget
import Domain.Management.Department
import Domain.Management.Dimension
import Domain.Management.Event
import Domain.Management.Hierarchy
import Domain.Management.Recurring
import Domain.Management.Tags
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Reason (Reason)


data ManagementState = ManagementState {
    dimensions :: !(Map DimensionId Dimension)
    , departments :: !(Map DepartmentId Department)
    , hierarchy :: !(Map Day HierarchyVersion)
    , recurring :: !(Map RecurringId RecurringTransaction)
    , tagOverrides :: !(Map LineId LineTags)
    , tagHistoryRev :: ![TagReassignment]
    , withdrawn :: !(Map EntryId Reason)
    , budgets :: !(Map BudgetId Budget)
    , allocations :: !(Map AllocationId AllocationRule)
    }
    deriving stock (Data, Eq, Generic, Show)


emptyManagement :: ManagementState
emptyManagement =
    ManagementState Map.empty Map.empty Map.empty Map.empty Map.empty [] Map.empty Map.empty Map.empty


applyEvent :: ManagementState -> ManagementEvent -> ManagementState
applyEvent state = \case
    DimensionRegistered i name -> state {dimensions = Map.insert i (createDimension i name) (dimensions state)}
    DimensionValueAdded i value -> onDimension i (withValue value)
    DimensionValueChanged i value _ -> onDimension i (withValue value)
    DimensionDeactivated i reason -> onDimension i (deactivated reason)
    DepartmentRegistered i input ->
        state {departments = Map.insert i (createDepartment i input) (departments state)}
    DepartmentClosed i day _ -> state {departments = Map.adjust (closed day) i (departments state)}
    HierarchyVersionAdopted version ->
        state {hierarchy = Map.insert (hierarchyEffectiveFrom version) version (hierarchy state)}
    RecurringRegistered i input -> state {recurring = Map.insert i (createRecurring i input) (recurring state)}
    RecurringAmountChanged i effectiveFrom amounts _ -> onRecurring i (withAmounts effectiveFrom amounts)
    RecurringStopped i on reason -> onRecurring i (stopped on reason)
    LineTagsReassigned reassignment ->
        state {
            tagOverrides =
                Map.insert
                    (LineId (tagEntry reassignment) (tagLine reassignment))
                    (tagAfter reassignment)
                    (tagOverrides state)
            , tagHistoryRev = reassignment : tagHistoryRev state
            }
    ReversalWithdrawn i reason -> state {withdrawn = Map.insert i reason (withdrawn state)}
    BudgetEditionRecorded i fiscalYear edition ->
        state {
            budgets =
                Map.alter (Just . maybe (createBudget i fiscalYear edition) (withEdition edition)) i (budgets state)
            }
    AllocationVersionAdopted i version ->
        state {
            allocations =
                Map.alter
                    (Just . maybe (mkAllocationRule i (version :| [])) (withAllocationVersion version))
                    i
                    (allocations state)
            }
    where
        onDimension i f = state {dimensions = Map.adjust f i (dimensions state)}
        onRecurring i f = state {recurring = Map.adjust f i (recurring state)}


findDimension :: DimensionId -> ManagementState -> Maybe Dimension
findDimension i = Map.lookup i . dimensions


findAllDimensions :: ManagementState -> [Dimension]
findAllDimensions = Map.elems . dimensions


findDepartment :: DepartmentId -> ManagementState -> Maybe Department
findDepartment i = Map.lookup i . departments


findAllDepartments :: ManagementState -> [Department]
findAllDepartments = Map.elems . departments


-- | 利用者が書いた名前の指す部門。二つ以上なら、どれを指すか決められない。
findDepartmentsKnownAs :: Text -> ManagementState -> [Department]
findDepartmentsKnownAs written = filter (isKnownAs written) . findAllDepartments


findRecurring :: RecurringId -> ManagementState -> Maybe RecurringTransaction
findRecurring i = Map.lookup i . recurring


findAllRecurring :: ManagementState -> [RecurringTransaction]
findAllRecurring = Map.elems . recurring


findBudget :: BudgetId -> ManagementState -> Maybe Budget
findBudget i = Map.lookup i . budgets


findAllBudgets :: ManagementState -> [Budget]
findAllBudgets = Map.elems . budgets


findAllocation :: AllocationId -> ManagementState -> Maybe AllocationRule
findAllocation i = Map.lookup i . allocations


findAllAllocations :: ManagementState -> [AllocationRule]
findAllAllocations = Map.elems . allocations


hierarchyVersions :: ManagementState -> [HierarchyVersion]
hierarchyVersions = Map.elems . hierarchy


-- | その日に有効な階層の版（適用開始日がその日以前で最も新しいもの）。
hierarchyAt :: Day -> ManagementState -> Maybe HierarchyVersion
hierarchyAt day = fmap snd . Map.lookupLE day . hierarchy


-- | その日の版で末端か（MG7）。版がなければ、登録済みの部門はすべて末端。
isLeafDepartment :: Day -> DepartmentId -> ManagementState -> Bool
isLeafDepartment day department state = case hierarchyAt day state of
    Nothing -> Map.member department (departments state)
    Just version -> isLeafIn version department


{- | その日の版に @changes@ を重ねた、登録済みの全部門の親。挙げなかった部門は、それまでの親のまま（版になければ最上位）。

版にない部門は明細に使えない（MG7）ので、挙げ忘れた部門が使えなくならないように、必ず全部門を並べる。
-}
revisedParents
    :: Day
    -> [(DepartmentId, Maybe DepartmentId)]
    -> ManagementState
    -> [(DepartmentId, Maybe DepartmentId)]
revisedParents day changes state =
    changes <> [(i, parentNow i) | i <- Map.keys (departments state), i `notElem` map fst changes]
    where
        parentNow i = hierarchyAt day state >>= join . Map.lookup i . hierarchyParents


-- | 明細の現在の割当：再分類があればそれ、なければ転記時の割当（MG4）。
effectiveTags :: ManagementState -> JournalEntry -> JournalLine -> LineTags
effectiveTags state entry line =
    Map.findWithDefault
        (lineTags line)
        (LineId (entryId entry) (lineNo line))
        (tagOverrides state)


tagHistory :: ManagementState -> [TagReassignment]
tagHistory = reverse . tagHistoryRev


isReversalWithdrawn :: EntryId -> ManagementState -> Bool
isReversalWithdrawn i = Map.member i . withdrawn


withdrawnReversals :: ManagementState -> Map EntryId Reason
withdrawnReversals = withdrawn
