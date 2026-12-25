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
    , DimensionValueInput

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
    , occurrenceEntries
    , unprocessedOccurrences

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

      -- * 状態
    , ManagementState
    , emptyManagement
    , findDimension
    , findAllDimensions
    , findDepartment
    , findAllDepartments
    , findRecurring
    , findAllRecurring
    , findBudget
    , findAllBudgets
    , findAllocation
    , findAllAllocations
    , hierarchyAt
    , hierarchyVersions
    , isLeafDepartment
    , departmentAncestors
    , effectiveTags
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
    , applyEvent
    , validateLineTags
    , TagProblem (..)
    , draftRecurrence
    , draftScheduledReversal
    , reversalWithdrawalsFor
    , recurrencePostingKey
    , reversalPostingKey
    )
where

import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List (sortOn, unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian, gregorianMonthLength, toGregorian)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Ledger.JournalEntry
    ( DraftInput (..)
    , EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , JournalEntry
    , JournalEvent (..)
    , JournalLine
    , LedgerState
    , LineInput (..)
    , Origin (..)
    , PostingKey (..)
    , ReversalPlan (..)
    , accountingDate
    , createDraftEntry
    , entryId
    , entryStatus
    , findEntry
    , findLine
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineResource
    , lineSide
    , lineSubaccount
    , lineTags
    , reversalPlan
    , reversedBy
    , scheduledReversals
    , standingEntries
    )
import Domain.Management.Tags
import Domain.Master.JournalTemplate
    ( JournalTemplateId
    , JournalTemplateState
    , TemplateLine (..)
    , findJournalTemplate
    , findJournalTemplateProblem
    , journalTemplateContent
    , jtLines
    )
import Domain.Master.Office (OfficeId, OfficeState, closedOn, findOffice, officeContent, openedOn)
import Domain.Period.FiscalYear
    ( FiscalYearId
    , PeriodLookupResult (..)
    , PeriodStatus (..)
    )
import Domain.Shared.DateRange (DateRange, mkDateRange, rangeEnd, rangeStart)
import Domain.Shared.Id (Id (..), LineId (..))
import Domain.Shared.Money (Currency (..), Money (..), Positive, mkPositive, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, check, failure, toEither)

import Domain.Book.Account qualified as Account
import Domain.Ledger.JournalEntry qualified as Journal


-- 分析軸 --------------------------------------------------------------------

data DimensionStatus = DimensionActive | DimensionInactive Reason
    deriving stock (Data, Eq, Generic, Show)


data DimensionValue = DimensionValue {
    valueId :: DimensionValueId
    , valueCode :: Text
    , valueName :: Text
    , validFrom :: Day
    , validTo :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


type DimensionValueInput = DimensionValue


data Dimension = Dimension {
    dimensionId :: DimensionId
    , dimensionName :: Text
    , dimensionValues :: Map DimensionValueId DimensionValue
    , dimensionStatus :: DimensionStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- 部門と階層 ----------------------------------------------------------------

data DepartmentInput = DepartmentInput {
    departmentCode :: Text
    , departmentName :: Text
    , departmentOpenedOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data Department = Department {
    departmentId :: DepartmentId
    , departmentContent :: DepartmentInput
    , departmentClosedOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 部門階層の版（MG6）。適用開始日ごとに持ち、過去の版は変えない。
data HierarchyVersion = HierarchyVersion {
    hierarchyEffectiveFrom :: Day
    , hierarchyParents :: Map DepartmentId (Maybe DepartmentId)
    , hierarchyReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


-- 定期取引 ------------------------------------------------------------------

data DayOfMonth = MonthDay Int | EndOfMonth
    deriving stock (Data, Eq, Generic, Ord, Show)


data Schedule = Monthly DayOfMonth | Yearly Int DayOfMonth
    deriving stock (Data, Eq, Generic, Ord, Show)


data RecurringStatus
    = RecurringActive
    | -- | この日から発生しない（前の日までの発生回は、止めた後も処理できる）
      RecurringInactive Day Reason
    deriving stock (Data, Eq, Generic, Show)


data RecurringInput = RecurringInput {
    riDescription :: Text
    , riTemplate :: Either JournalTemplateId (NonEmpty TemplateLine)
    , riSchedule :: Schedule
    , riAmounts :: [(Day, [(Int, Positive)])]
    -- ^ 適用開始日 → 明細番号ごとの金額（履歴）
    , riStartsOn :: Day
    , riEndsOn :: Maybe Day
    }
    deriving stock (Data, Eq, Generic, Show)


data RecurringTransaction = RecurringTransaction {
    recurringId :: RecurringId
    , recurringContent :: RecurringInput
    , recurringStatus :: RecurringStatus
    }
    deriving stock (Data, Eq, Generic, Show)


-- 再分類の履歴 --------------------------------------------------------------

data TagReassignment = TagReassignment {
    tagEntry :: EntryId
    , tagLine :: Int
    , tagBefore :: LineTags
    , tagAfter :: LineTags
    , tagReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


-- 予算（6.24.5） --------------------------------------------------------------

-- | 予算のセル：勘定科目 × 期間 × 分析軸の割当。
data BudgetCellKey = BudgetCellKey {
    bcAccount :: Account.AccountId
    , bcPeriod :: PeriodKey
    , bcTags :: LineTags
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 予算の版（当初・修正）。追記だけし、過去の版は変えない。
data BudgetEdition = BudgetEdition {
    beLabel :: Text
    , beReason :: Reason
    , beCells :: Map BudgetCellKey Money
    }
    deriving stock (Data, Eq, Generic, Show)


data Budget = Budget {
    budgetId :: BudgetId
    , budgetFiscalYear :: FiscalYearId
    , budgetEditions :: NonEmpty BudgetEdition
    }
    deriving stock (Data, Eq, Generic, Show)


-- 費用配賦（6.24.6） ----------------------------------------------------------

-- | 配賦の基準の種類。
data BasisKind
    = AreaBasis
    | HeadcountBasis
    | SalesBasis
    | WorkHoursBasis
    | CustomBasis Text
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 配賦の表示：同じ科目のまま割当を付けるか、表示区分の科目へ振り替えるか。
data AllocationPresentation
    = SameLineAllocation
    | ReclassifyAllocation Account.AccountId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 配賦規則の版。名前は画面で規則を識別する業務語。
data AllocationVersion = AllocationVersion {
    avName :: Text
    , avEffectiveFrom :: Day
    , avSourceAccount :: Account.AccountId
    , avSourceTags :: LineTags
    , avTargets :: NonEmpty LineTags
    , avBasis :: BasisKind
    , avPresentation :: AllocationPresentation
    }
    deriving stock (Data, Eq, Generic, Show)


{- | 配賦規則：最初の版を必ず持ち（版のない規則は作れない）、後の版を適用開始日で持つ。
構成子は公開せず、'mkAllocationRule' と版の採用（'AllocationVersionAdopted'）だけが作る。
-}
data AllocationRule = AllocationRule {
    allocationId :: AllocationId
    , ruleEarliest :: AllocationVersion
    , ruleLater :: Map Day AllocationVersion
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 適用開始日ごとのすべての版。
allocationVersions :: AllocationRule -> Map Day AllocationVersion
allocationVersions rule =
    Map.insert (avEffectiveFrom (ruleEarliest rule)) (ruleEarliest rule) (ruleLater rule)


-- | 適用開始日の最も早い版。
earliestAllocationVersion :: AllocationRule -> AllocationVersion
earliestAllocationVersion = ruleEarliest


-- | 版を加える（同じ適用開始日なら置き換える）。最初の版より早ければ、それが最初の版になる。
withAllocationVersion :: AllocationVersion -> AllocationRule -> AllocationRule
withAllocationVersion version rule = case compare (avEffectiveFrom version) (avEffectiveFrom earliest) of
    LT ->
        rule {
            ruleEarliest = version
            , ruleLater = Map.insert (avEffectiveFrom earliest) earliest (ruleLater rule)
            }
    EQ -> rule {ruleEarliest = version}
    GT -> rule {ruleLater = Map.insert (avEffectiveFrom version) version (ruleLater rule)}
    where
        earliest = ruleEarliest rule


-- | 配賦先ごとの基準の値と、その出典・測定日。
data BasisValue = BasisValue {
    bvTarget :: LineTags
    , bvValue :: Rational
    , bvSource :: Text
    , bvMeasuredOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 配賦の1行：丸める前の値・結果・端数の配分を記録する（MG14）。
data AllocationLineResult = AllocationLineResult {
    alTarget :: LineTags
    , alBasisValue :: Rational
    , alExact :: Rational
    , alAmount :: Integer
    , alRemainderBonus :: Bool
    }
    deriving stock (Data, Eq, Generic, Show)


data AllocationResult = AllocationResult {
    arRule :: AllocationId
    , arVersionFrom :: Day
    , arPeriod :: PeriodKey
    , arSourceAmount :: Integer
    , arLines :: [AllocationLineResult]
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 配賦規則を作る（最初の版と、後から加える版から。状態への登録は 'AdoptAllocationVersion'）。
mkAllocationRule :: AllocationId -> NonEmpty AllocationVersion -> AllocationRule
mkAllocationRule i (initial :| rest) = foldl' (flip withAllocationVersion) (AllocationRule i initial Map.empty) rest


-- | その日に有効な配賦規則の版。
allocationVersionAt :: Day -> AllocationRule -> Maybe AllocationVersion
allocationVersionAt day rule =
    snd <$> Map.lookupLE day (allocationVersions rule)


{- | 配賦額の計算（6.24.6、MG14）。

丸める前は有理数で持ち、切り捨ての端数は小数部の大きい順
（同順位は配賦先の順）に1ずつ配る。合計は配賦元に一致し、
配賦額は非負になる。配賦元が負・基準が負・基準の欠落・
基準の合計が0の場合は拒否する。
-}
calculateAllocation
    :: AllocationRule
    -> Day
    -> PeriodKey
    -> Integer
    -> [BasisValue]
    -> Either [ManagementError] AllocationResult
calculateAllocation rule day period amount basisValues =
    case allocationVersionAt day rule of
        Nothing -> Left [AllocationVersionNotFound (allocationId rule) day]
        Just version ->
            let
                targets = toList (avTargets version)
                byTarget = Map.fromList [(bvTarget b, b) | b <- basisValues]
                missing = [t | t <- targets, Map.notMember t byTarget]
                weights = [maybe 0 bvValue (Map.lookup t byTarget) | t <- targets]
                totalWeight = sum weights
                errors =
                    [AllocationSourceNegative amount | amount < 0]
                        <> [AllocationBasisMissing t | t <- missing]
                        <> [ AllocationBasisNegative t w
                           | (t, w) <- zip targets weights
                           , w < 0
                           ]
                        <> [AllocationBasisTotalZero | totalWeight <= 0]
            in
                if not (null errors)
                    then Left errors
                    else
                        let
                            exacts =
                                [ fromInteger amount * w / totalWeight
                                | w <- weights
                                ]
                            floors' = map floor exacts
                            remainder = fromInteger (amount - sum floors') :: Int
                            ranked =
                                sortOn
                                    (\(i, t, e) -> (negate (e - fromInteger (floor e)), t, i))
                                    (zip3 [0 :: Int ..] targets exacts)
                            bonusIndexes =
                                Set.fromList [i | (i, _, _) <- take remainder ranked]
                            lines' =
                                [ AllocationLineResult {
                                    alTarget = t
                                    , alBasisValue = w
                                    , alExact = e
                                    , alAmount = f + (if Set.member i bonusIndexes then 1 else 0)
                                    , alRemainderBonus = Set.member i bonusIndexes
                                    }
                                | (i, t, w, e, f) <-
                                    zip5 [0 :: Int ..] targets weights exacts floors'
                                ]
                        in
                            Right
                                AllocationResult {
                                    arRule = allocationId rule
                                    , arVersionFrom = avEffectiveFrom version
                                    , arPeriod = period
                                    , arSourceAmount = amount
                                    , arLines = lines'
                                    }
    where
        zip5 as bs cs ds es =
            [(a, b, c, d, e) | (a, (b, (c, (d, e)))) <- zip as (zip bs (zip cs (zip ds es)))]


-- | 配賦の転記キー（MG15：同じ規則・同じ期間の確定は高々一つ）。
allocationPostingKey :: AllocationId -> PeriodKey -> PostingKey
allocationPostingKey i period =
    PostingKey
        ( "allocation/"
            <> uuidText i
            <> "/"
            <> T.show (periodKeyYear period)
            <> "-"
            <> T.show (periodKeyMonth period)
        )


-- 状態 ----------------------------------------------------------------------

data ManagementState = ManagementState {
    dimensions :: Map DimensionId Dimension
    , departments :: Map DepartmentId Department
    , hierarchy :: Map Day HierarchyVersion
    , recurring :: Map RecurringId RecurringTransaction
    , tagOverrides :: Map LineId LineTags
    , tagHistoryRev :: [TagReassignment]
    , withdrawn :: Map EntryId Reason
    , budgets :: Map BudgetId Budget
    , allocations :: Map AllocationId AllocationRule
    }
    deriving stock (Data, Eq, Generic, Show)


emptyManagement :: ManagementState
emptyManagement =
    ManagementState Map.empty Map.empty Map.empty Map.empty Map.empty [] Map.empty Map.empty Map.empty


findDimension :: DimensionId -> ManagementState -> Maybe Dimension
findDimension i = Map.lookup i . dimensions


findAllDimensions :: ManagementState -> [Dimension]
findAllDimensions = Map.elems . dimensions


findDepartment :: DepartmentId -> ManagementState -> Maybe Department
findDepartment i = Map.lookup i . departments


findAllDepartments :: ManagementState -> [Department]
findAllDepartments = Map.elems . departments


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
hierarchyAt day state =
    case Map.lookupLE day (hierarchy state) of
        Just (_, version) -> Just version
        Nothing -> Nothing


-- | その日の版で末端か（MG7）。版がなければ全部門が末端、版に無い部門は末端でない。
isLeafDepartment :: Day -> DepartmentId -> ManagementState -> Bool
isLeafDepartment day dept state = case hierarchyAt day state of
    Nothing -> isJust (findDepartment dept state)
    Just version ->
        Map.member dept (hierarchyParents version)
            && dept `notElem` mapMaybe id (Map.elems (hierarchyParents version))


-- | 部門の祖先（親から根の順）。版がなければ空。
departmentAncestors :: HierarchyVersion -> DepartmentId -> [DepartmentId]
departmentAncestors version = go Set.empty
    where
        go seen dept
            | Set.member dept seen = []
            | otherwise = case Map.lookup dept (hierarchyParents version) of
                Just (Just parent) -> parent : go (Set.insert dept seen) parent
                _ -> []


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


-- コマンド・イベント・エラー ------------------------------------------------

data ManagementCommand
    = RegisterDimension DimensionId Text
    | AddDimensionValue DimensionId DimensionValueInput
    | ChangeDimensionValue DimensionId DimensionValueInput Reason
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
    | DraftRejected [Journal.JournalError]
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
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 判断に必要な他集約の読み取り専用の情報。
data ManagementContext = ManagementContext {
    managementOffices :: OfficeState
    , managementLedger :: LedgerState
    , managementTemplates :: JournalTemplateState
    , managementPeriodOf :: Day -> PeriodLookupResult
    }


blank :: Text -> Bool
blank = T.null . T.strip


decide
    :: ManagementContext
    -> ManagementCommand
    -> ManagementState
    -> Either [ManagementError] [ManagementEvent]
decide ctx command state = case command of
    RegisterDimension i name ->
        toEither $
            [DimensionRegistered i name]
                <$ ( check (isNothing (findDimension i state)) (DuplicateDimensionId i)
                        *> check (not (blank name)) BlankDimensionName
                   )
    AddDimensionValue i value -> withDimension i \dimension ->
        toEither $
            [DimensionValueAdded i value]
                <$ validateValue dimension value Nothing
    ChangeDimensionValue i value r -> withDimension i \dimension ->
        toEither $
            [DimensionValueChanged i value r]
                <$ ( check
                        (Map.member (valueId value) (dimensionValues dimension))
                        (DimensionValueNotFound i (valueId value))
                        *> validateValue dimension value (Just (valueId value))
                   )
    DeactivateDimension i r -> withDimension i \dimension ->
        if dimensionStatus dimension == DimensionActive
            then Right [DimensionDeactivated i r]
            else Left [DimensionAlreadyInactive i]
    RegisterDepartment i input ->
        toEither $
            [DepartmentRegistered i input]
                <$ ( check (isNothing (findDepartment i state)) (DuplicateDepartmentId i)
                        *> check (not (blank (departmentCode input))) BlankDepartmentCode
                        *> check (not (blank (departmentName input))) BlankDepartmentName
                        *> check
                            ( departmentCode input
                                `notElem` map (departmentCode . departmentContent) (findAllDepartments state)
                            )
                            (DuplicateDepartmentCode (departmentCode input))
                   )
    CloseDepartment i day r -> case findDepartment i state of
        Nothing -> Left [DepartmentNotFound i]
        Just dept ->
            toEither $
                [DepartmentClosed i day r]
                    <$ ( check (isNothing (departmentClosedOn dept)) (DepartmentAlreadyClosed i)
                            *> check
                                (departmentOpenedOn (departmentContent dept) <= day)
                                (InvalidDepartmentDates i)
                       )
    AdoptHierarchyVersion effectiveFrom parents r ->
        toEither $
            [HierarchyVersionAdopted (HierarchyVersion effectiveFrom (Map.fromList parents) r)]
                <$ validateHierarchy effectiveFrom parents
    RegisterRecurring i input ->
        toEither $
            [RecurringRegistered i input]
                <$ ( check (isNothing (findRecurring i state)) (DuplicateRecurringId i)
                        *> validateRecurring input
                   )
    ChangeRecurringAmount i effectiveFrom amounts r -> withRecurring i \rec ->
        toEither $
            [RecurringAmountChanged i effectiveFrom amounts r]
                <$ validateAmounts (withAmounts effectiveFrom amounts (recurringContent rec))
    WithdrawReversal i r -> do
        _ <- findStandingPlan ctx i state
        case existingReversalEntry ctx i of
            Just existing -> Left [ReversalAlreadyDrafted i existing]
            Nothing -> Right [ReversalWithdrawn i r]
    StopRecurring i on r -> withRecurring i \rec ->
        if recurringStatus rec == RecurringActive
            then Right [RecurringStopped i on r]
            else Left [RecurringAlreadyStopped i]
    ReassignLineTags entry lineNo' tags r -> reassign entry lineNo' tags r
    RecordBudgetEdition i fiscalYear edition ->
        toEither $
            [BudgetEditionRecorded i fiscalYear edition]
                <$ ( check (not (blank (beLabel edition))) BlankBudgetLabel
                        *> case findBudget i state of
                            Nothing -> check True BlankBudgetLabel
                            Just budget ->
                                check
                                    (budgetFiscalYear budget == fiscalYear)
                                    ( BudgetFiscalYearMismatch
                                        i
                                        (budgetFiscalYear budget)
                                        fiscalYear
                                    )
                   )
    AdoptAllocationVersion i version ->
        let
            targets = toList (avTargets version)
            duplicates =
                [ t
                | t <- targets
                , length (filter (== t) targets) > 1
                ]
        in
            toEither $
                [AllocationVersionAdopted i version]
                    <$ ( check (not (blank (avName version))) BlankAllocationName
                            *> traverse_ (failure . pure . DuplicateAllocationTarget) duplicates
                            *> check
                                ( case avBasis version of
                                    CustomBasis name -> not (blank name)
                                    _ -> True
                                )
                                BlankBasisKind
                            *> check
                                ( maybe
                                    True
                                    ( Map.notMember
                                        (avEffectiveFrom version)
                                        . allocationVersions
                                    )
                                    (findAllocation i state)
                                )
                                (AllocationVersionExists i (avEffectiveFrom version))
                       )
    where
        withDimension i k = maybe (Left [DimensionNotFound i]) k (findDimension i state)
        withRecurring i k = maybe (Left [RecurringNotFound i]) k (findRecurring i state)

        validateValue dimension value self =
            check (not (blank (valueCode value))) BlankDimensionValueCode
                *> check (not (blank (valueName value))) BlankDimensionValueName
                *> check
                    (maybe True (validFrom value <=) (validTo value))
                    (InvalidDimensionValueDates (valueId value))
                *> check
                    ( self == Just (valueId value)
                        || not (Map.member (valueId value) (dimensionValues dimension))
                    )
                    (DuplicateDimensionValueId (dimensionId dimension) (valueId value))
                *> check
                    ( valueCode value
                        `notElem` [ valueCode v
                                  | v <- Map.elems (dimensionValues dimension)
                                  , Just (valueId v) /= self
                                  ]
                    )
                    (DuplicateDimensionValueCode (dimensionId dimension) (valueCode value))

        validateHierarchy effectiveFrom parents =
            check (not (Map.member effectiveFrom (hierarchy state))) (HierarchyVersionExists effectiveFrom)
                *> traverse_
                    (failure . pure . HierarchyUnknownDepartment)
                    [ dept
                    | (dept, parent) <- parents
                    , dept' <- dept : maybe [] pure parent
                    , isNothing (findDepartment dept' state)
                    ]
                *> traverse_
                    (failure . pure . HierarchyDuplicateDepartment)
                    duplicates
                *> traverse_
                    (failure . pure . HierarchyCycle)
                    [dept | dept <- map fst parents, reachesSelf dept]
            where
                duplicates =
                    Map.keys
                        ( Map.filter
                            (> (1 :: Int))
                            (Map.fromListWith (+) [(dept, 1) | (dept, _) <- parents])
                        )
                parentOf = Map.fromList parents
                reachesSelf start = go Set.empty start
                    where
                        go seen dept = case Map.lookup dept parentOf of
                            Just (Just parent)
                                | parent == start -> True
                                | Set.member parent seen -> True
                                | otherwise -> go (Set.insert dept seen) parent
                            _ -> False

        validateRecurring input =
            check (not (blank (riDescription input))) BlankRecurringDescription
                *> check
                    (maybe True (riStartsOn input <=) (riEndsOn input))
                    InvalidRecurringDates
                *> check (validSchedule (riSchedule input)) InvalidSchedule
                *> validateAmounts input
                *> case riTemplate input of
                    Left templateId ->
                        check
                            (isJust (findJournalTemplate templateId (managementTemplates ctx)))
                            (TemplateUnavailable templateId)
                    Right lines' ->
                        check
                            ( any ((== Account.Debit) . tlSide) (toList lines')
                                && any ((== Account.Credit) . tlSide) (toList lines')
                            )
                            RecurringOneSided

        -- 金額が決まっていない明細があれば、貸借は下書きのときに確かめる
        validateAmounts input =
            validateAmountLines ctx input (map snd (riAmounts input))
                *> traverse_
                    (failure . pure . RecurringAmountsUnbalanced)
                    [ from
                    | from <- nubOrd (riStartsOn input : map fst (riAmounts input))
                    , Right lines' <- [linesOn ctx input from Map.empty]
                    , not (isBalancedInput lines')
                    ]

        reassign entry lineNo' tags r = case findEntry entry (managementLedger ctx) of
            Nothing -> Left [ReassignEntryNotFound entry]
            Just found
                | entryStatus found /= Posted -> Left [ReassignEntryNotPosted entry]
                | otherwise -> case findLine lineNo' found of
                    Nothing -> Left [ReassignLineNotFound entry lineNo']
                    Just line ->
                        let
                            before = effectiveTags state found line
                            problems =
                                validateLineTags
                                    state
                                    (managementOffices ctx)
                                    (accountingDate found)
                                    tags
                        in
                            toEither $
                                [LineTagsReassigned (TagReassignment entry lineNo' before tags r)]
                                    <$ ( check (before /= tags) (ReassignTagsUnchanged entry lineNo')
                                            *> check (null problems) (InvalidLineTags problems)
                                       )


validSchedule :: Schedule -> Bool
validSchedule = \case
    Monthly dom -> validDayOfMonth dom
    Yearly month dom -> 1 <= month && month <= 12 && validDayOfMonth dom
    where
        validDayOfMonth = \case
            MonthDay n -> 1 <= n && n <= 31
            EndOfMonth -> True


applyEvent :: ManagementState -> ManagementEvent -> ManagementState
applyEvent state = \case
    DimensionRegistered i name ->
        state {dimensions = Map.insert i (Dimension i name Map.empty DimensionActive) (dimensions state)}
    DimensionValueAdded i value -> onDimension i \d ->
        d {dimensionValues = Map.insert (valueId value) value (dimensionValues d)}
    DimensionValueChanged i value _ -> onDimension i \d ->
        d {dimensionValues = Map.insert (valueId value) value (dimensionValues d)}
    DimensionDeactivated i r -> onDimension i \d -> d {dimensionStatus = DimensionInactive r}
    DepartmentRegistered i input ->
        state {departments = Map.insert i (Department i input Nothing) (departments state)}
    DepartmentClosed i day _ ->
        state {
            departments =
                Map.adjust (\d -> d {departmentClosedOn = Just day}) i (departments state)
            }
    HierarchyVersionAdopted version ->
        state {
            hierarchy =
                Map.insert (hierarchyEffectiveFrom version) version (hierarchy state)
            }
    RecurringRegistered i input ->
        state {recurring = Map.insert i (RecurringTransaction i input RecurringActive) (recurring state)}
    RecurringAmountChanged i effectiveFrom amounts _ ->
        state {
            recurring =
                Map.adjust
                    ( \rec ->
                        rec {recurringContent = withAmounts effectiveFrom amounts (recurringContent rec)}
                    )
                    i
                    (recurring state)
            }
    RecurringStopped i on r ->
        state {
            recurring =
                Map.adjust (\rec -> rec {recurringStatus = RecurringInactive on r}) i (recurring state)
            }
    LineTagsReassigned reassignment ->
        state {
            tagOverrides =
                Map.insert
                    (LineId (tagEntry reassignment) (tagLine reassignment))
                    (tagAfter reassignment)
                    (tagOverrides state)
            , tagHistoryRev = reassignment : tagHistoryRev state
            }
    ReversalWithdrawn i r -> state {withdrawn = Map.insert i r (withdrawn state)}
    BudgetEditionRecorded i fiscalYear edition ->
        state {
            budgets =
                Map.alter
                    ( \case
                        Nothing -> Just (Budget i fiscalYear (edition :| []))
                        Just budget ->
                            Just
                                budget {
                                    budgetEditions =
                                        budgetEditions budget <> (edition :| [])
                                    }
                    )
                    i
                    (budgets state)
            }
    AllocationVersionAdopted i version ->
        state {
            allocations =
                Map.alter
                    ( \case
                        Nothing -> Just (mkAllocationRule i (version :| []))
                        Just rule -> Just (withAllocationVersion version rule)
                    )
                    i
                    (allocations state)
            }
    where
        onDimension i f = state {dimensions = Map.adjust f i (dimensions state)}


{- | 明細の割当が会計日に使えるか（MG3・MG7）。

拠点は開設日から閉鎖日まで、部門は開設中でその日の階層の末端、
分析軸の値は有効期間内で軸が使用停止していないこと。
過去の割当の解決（集計）には使わない。停止後も集計では解決できる。
-}
validateLineTags :: ManagementState -> OfficeState -> Day -> LineTags -> [TagProblem]
validateLineTags state offices day tags =
    officeProblem <> departmentProblem <> customProblems
    where
        officeProblem = case tagOffice tags of
            Nothing -> []
            Just i -> case findOffice i offices of
                Just office
                    | openedOn (officeContent office) <= day
                    , maybe True (day <=) (closedOn office) ->
                        []
                _ -> [OfficeProblem i]
        departmentProblem = case tagDepartment tags of
            Nothing -> []
            Just i -> case findDepartment i state of
                Just dept
                    | departmentOpenedOn (departmentContent dept) <= day
                    , maybe True (day <=) (departmentClosedOn dept)
                    , isLeafDepartment day i state ->
                        []
                _ -> [DepartmentProblem i]
        customProblems =
            [ DimensionValueProblem dimension value
            | (dimension, value) <- Map.toList (tagCustom tags)
            , not (valueUsable dimension value)
            ]
        valueUsable dimension value = case findDimension dimension state of
            Just found
                | dimensionStatus found == DimensionActive
                , Just v <- Map.lookup value (dimensionValues found) ->
                    validFrom v <= day && maybe True (day <=) (validTo v)
            _ -> False


-- 発生回 --------------------------------------------------------------------

-- | 期間内の発生回（純粋関数）。存在しない日はその月の末日に寄せる。
occurrences :: RecurringTransaction -> DateRange -> [Occurrence]
occurrences rec range =
    [ Occurrence (recurringId rec) day
    | day <- occurrenceDays (riSchedule input) (rangeStart range) (rangeEnd range)
    , isInForce rec day
    ]
    where
        input = recurringContent rec


-- | 開始日・終了日・止めた日の範囲の中か。
isInForce :: RecurringTransaction -> Day -> Bool
isInForce rec day =
    riStartsOn input <= day
        && all (day <=) (riEndsOn input)
        && case recurringStatus rec of
            RecurringActive -> True
            RecurringInactive from _ -> day < from
    where
        input = recurringContent rec


occurrenceDays :: Schedule -> Day -> Day -> [Day]
occurrenceDays schedule from to = case schedule of
    Monthly dom ->
        [ dayInMonth year month dom
        | (year, month) <- monthsBetween from to
        , let
            day = dayInMonth year month dom
        , from <= day && day <= to
        ]
    Yearly month dom ->
        [ day
        | year <- [fst3 (toGregorian from) .. fst3 (toGregorian to)]
        , let
            day = dayInMonth year month dom
        , from <= day && day <= to
        ]
    where
        fst3 (y, _, _) = y


monthsBetween :: Day -> Day -> [(Integer, Int)]
monthsBetween from to =
    takeWhile (<= (toYear, toMonth)) (iterate next (fromYear, fromMonth))
    where
        (fromYear, fromMonth, _) = toGregorian from
        (toYear, toMonth, _) = toGregorian to
        next (year, 12) = (year + 1, 1)
        next (year, month) = (year, month + 1)


dayInMonth :: Integer -> Int -> DayOfMonth -> Day
dayInMonth year month = \case
    EndOfMonth -> fromGregorian year month (gregorianMonthLength year month)
    MonthDay n ->
        fromGregorian year month (min n (gregorianMonthLength year month))


-- | その日が発生回か（開始・終了・止めた日の範囲内）。
isOccurrenceDay :: RecurringTransaction -> Day -> Bool
isOccurrenceDay rec day =
    day `elem` occurrenceDays (riSchedule (recurringContent rec)) day day
        && isInForce rec day


recurrencePostingKey :: Occurrence -> PostingKey
recurrencePostingKey occ =
    PostingKey
        ( "recurrence/"
            <> uuidText (occurrenceRecurring occ)
            <> "/"
            <> T.pack (show (occurrenceDay occ))
        )


reversalPostingKey :: EntryId -> PostingKey
reversalPostingKey i = PostingKey ("reversal/" <> uuidText i)


uuidText :: Id k -> Text
uuidText (Id u) = UUID.toText u


-- 下書きの生成（確定しない） ------------------------------------------------

{- | 発生回の下書きを作る（MG9）。

既に下書き・確定の仕訳がある発生回は作らない。転記キーの一意性（J7）でも二重の確定を防ぐ。
取り消した仕訳は数えないので、取り消した後には作り直せる。
毎回額の違う取引のために、この回だけの金額を明細の番号ごとに渡せる（履歴は変えない）。
証憑の有無は 'Query.RecurringView' が示す。
-}
draftRecurrence
    :: ManagementContext
    -> EntryId
    -> Occurrence
    -> [(Int, Positive)]
    -> ManagementState
    -> Either [ManagementError] JournalEvent
draftRecurrence ctx newEntry occ given state = do
    rec <-
        maybe
            (Left [RecurringNotFound (occurrenceRecurring occ)])
            Right
            (findRecurring (occurrenceRecurring occ) state)
    toEither $
        traverse_
            (failure . pure . OccurrenceAfterStop occ)
            [from | RecurringInactive from _ <- [recurringStatus rec], from <= day]
    toEither $ check (isOccurrenceDay rec day) (NotOccurrenceDay occ)
    toEither $
        traverse_
            (failure . pure . OccurrenceAlreadyDrafted occ . entryId)
            (Map.lookup occ (occurrenceEntries (managementLedger ctx)))
    toEither $ validateAmountLines ctx (recurringContent rec) [given]
    lines' <- linesOn ctx (recurringContent rec) day (Map.fromList given)
    toEither $ check (isBalancedInput lines') (RecurringAmountsUnbalanced day)
    let
        input =
            DraftInput {
                diKind = Regular
                , diDate = day
                , diDescription = riDescription (recurringContent rec)
                , diLines = lines'
                , diOrigin = FromRecurrence occ
                , diPostingKey = Just (recurrencePostingKey occ)
                , diReversal = Nothing
                }
    first (pure . DraftRejected) (JournalDrafted <$> createDraftEntry newEntry input)
    where
        day = occurrenceDay occ


-- | 発生回ごとの、会計上の効果を持つ仕訳か下書き（取り消したものは含まない）。
occurrenceEntries :: LedgerState -> Map Occurrence JournalEntry
occurrenceEntries = standingEntries \case
    FromRecurrence occ -> Just occ
    _ -> Nothing


-- | 発生日がその日までに来ていて、仕訳も下書きもない発生回（発生日の順）。止めた取引の、止める前の回も含む。
unprocessedOccurrences :: Day -> ManagementState -> LedgerState -> [Occurrence]
unprocessedOccurrences today state ledger =
    sortOn
        occurrenceDay
        [ occ
        | rec <- findAllRecurring state
        , Just range <- [mkDateRange (riStartsOn (recurringContent rec)) today]
        , occ <- occurrences rec range
        , occ `Map.notMember` entries
        ]
    where
        entries = occurrenceEntries ledger


-- | その日の回の明細。金額の決まっていない明細があれば、その番号を返す。
occurrenceLines
    :: ManagementContext -> RecurringTransaction -> Day -> Either [ManagementError] [LineInput]
occurrenceLines ctx rec day = linesOn ctx (recurringContent rec) day Map.empty


-- | 金額を渡した明細の番号が、型の明細にあり、一度の指定で重ならないこと。
validateAmountLines
    :: ManagementContext -> RecurringInput -> [[(Int, Positive)]] -> Validation [ManagementError] ()
validateAmountLines ctx input amounts =
    traverse_
        (failure . pure . RecurringLineUnknown)
        (nubOrd [n | (n, _) <- concat amounts, n < 1 || n > count])
        *> traverse_
            (failure . pure . RecurringLineDuplicated)
            ( nubOrd
                [ n
                | group <- amounts
                , (n, times) <- Map.toList (Map.fromListWith (+) [(n, 1 :: Int) | (n, _) <- group])
                , times > 1
                ]
            )
    where
        count = either (const 0) length (templateLinesOf ctx input)


isBalancedInput :: [LineInput] -> Bool
isBalancedInput lines' = total Account.Debit == total Account.Credit
    where
        total on = sum [minor (toMoney (liAmount l)) | l <- lines', liSide l == on]


templateLinesOf :: ManagementContext -> RecurringInput -> Either [ManagementError] [TemplateLine]
templateLinesOf ctx input = case riTemplate input of
    Right lines' -> Right (toList lines')
    Left templateId -> case findJournalTemplate templateId (managementTemplates ctx) of
        Just template
            | isNothing (findJournalTemplateProblem (managementTemplates ctx) templateId) ->
                Right (toList (jtLines (journalTemplateContent template)))
        _ -> Left [TemplateUnavailable templateId]


-- | この回だけの金額、適用開始日ごとの金額、型の金額の順に使う。
linesOn
    :: ManagementContext
    -> RecurringInput
    -> Day
    -> Map Int Positive
    -> Either [ManagementError] [LineInput]
linesOn ctx input day given = do
    numbered <- zip [1 ..] <$> templateLinesOf ctx input
    let
        overrides = given <> amountsAt input day
        amountOf n line = maybe (tlAmount line) Just (Map.lookup n overrides)
        missing = [n | (n, line) <- numbered, isNothing (amountOf n line)]
    if null missing
        then
            Right
                [ LineInput {
                    liAccount = tlAccount line
                    , liSubaccount = tlSubaccount line
                    , liSide = tlSide line
                    , liAmount = amount
                    , liCounterparty = tlCounterparty line
                    , liDueDate = Nothing
                    , liMemo = Nothing
                    , liResource = Nothing
                    , liTags = emptyLineTags
                    }
                | (n, line) <- numbered
                , Just amount <- [amountOf n line]
                ]
        else Left (map MissingTemplateAmount missing)


-- | 適用開始日の金額を足す。同じ日のものがあれば置き換える。
withAmounts :: Day -> [(Int, Positive)] -> RecurringInput -> RecurringInput
withAmounts from amounts input =
    input {riAmounts = sortOn fst ((from, amounts) : filter ((/= from) . fst) (riAmounts input))}


-- | 発生日に適用される金額の上書き（適用開始日がその日以前で最も新しい履歴）。
amountsAt :: RecurringInput -> Day -> Map Int Positive
amountsAt input day =
    maybe
        Map.empty
        (Map.fromList . snd . snd)
        (unsnoc (filter ((<= day) . fst) (sortOn fst (riAmounts input))))


{- | 期首の取崩しの下書きを作る（MG11・MG12）。

元の仕訳の全明細の貸借を反転し、'LineTags' を引き継ぐ。会計日は
@reverseOn@。到来前・取りやめ済み・既に下書き／確定がある場合は作らない。
期間が Open でない場合も作らない（J5）。
-}
draftScheduledReversal
    :: ManagementContext
    -> EntryId
    -> EntryId
    -> Day
    -> ManagementState
    -> Either [ManagementError] JournalEvent
draftScheduledReversal ctx newEntry original today state = do
    (entry, plan) <- findStandingPlan ctx original state
    draftOf entry plan
    where
        draftOf entry plan
            | today < reverseOn plan = Left [ReversalNotDue original (reverseOn plan)]
            | Just existing <- existingReversalEntry ctx original =
                Left [ReversalAlreadyDrafted original existing]
            | not (periodOpen (reverseOn plan)) = Left [ReversalPeriodNotOpen original (reverseOn plan)]
            | otherwise =
                let
                    input =
                        DraftInput {
                            diKind = Regular
                            , diDate = reverseOn plan
                            , diDescription = Journal.description entry
                            , diLines =
                                [ LineInput {
                                    liAccount = lineAccount line
                                    , liSubaccount = lineSubaccount line
                                    , liSide = Account.opposite (lineSide line)
                                    , liAmount = lineAmount line
                                    , liCounterparty = lineCounterparty line
                                    , liDueDate = lineDueDate line
                                    , liMemo = lineMemo line
                                    , liResource = lineResource line
                                    , liTags = effectiveTags state entry line
                                    }
                                | line <- journalLines entry
                                ]
                            , diOrigin = ScheduledReversalOf original
                            , diPostingKey = Just (reversalPostingKey original)
                            , diReversal = Nothing
                            }
                in
                    either
                        (Left . pure . DraftRejected)
                        (Right . JournalDrafted)
                        (createDraftEntry newEntry input)
        periodOpen day = case managementPeriodOf ctx day of
            InPeriod _ Open -> True
            _ -> False


-- | 効力のある仕訳と、取りやめていない期首の取崩しの予定（MG13）。
findStandingPlan
    :: ManagementContext
    -> EntryId
    -> ManagementState
    -> Either [ManagementError] (JournalEntry, ReversalPlan)
findStandingPlan ctx i state = case findEntry i (managementLedger ctx) of
    Nothing -> Left [ReversalEntryNotFound i]
    Just entry
        | entryStatus entry /= Posted -> Left [ReversalEntryNotPosted i]
        | isJust (reversedBy entry) || isReversalWithdrawn i state -> Left [ReversalAlreadyWithdrawn i]
        | otherwise -> maybe (Left [ReversalPlanMissing i]) (Right . (entry,)) (reversalPlan entry)


-- | 予定の日がその日までに来ていて、まだ下書きもない取崩し（予定の日の順。FR-MGT-004）。
unprocessedReversals :: Day -> ManagementState -> LedgerState -> [(EntryId, Day)]
unprocessedReversals today state ledger =
    sortOn
        snd
        [ (entryId e, reverseOn plan)
        | e <- findPostedEntries ledger
        , Just plan <- [reversalPlan e]
        , reverseOn plan <= today
        , isNothing (reversedBy e)
        , not (isReversalWithdrawn (entryId e) state)
        , entryId e `Map.notMember` made
        ]
    where
        made = scheduledReversals ledger


existingReversalEntry :: ManagementContext -> EntryId -> Maybe EntryId
existingReversalEntry ctx original =
    entryId <$> Map.lookup original (scheduledReversals (managementLedger ctx))


{- | 取消・訂正された仕訳の逆仕訳予定を取りやめるイベント（MG13）。

予定を持ち、まだ取りやめていない仕訳についてだけ返す。帳簿の判断
（"Domain.Book"）が取消・訂正と同じ Tx に含める。
-}
reversalWithdrawalsFor
    :: LedgerState -> ManagementState -> [EntryId] -> Reason -> [ManagementEvent]
reversalWithdrawalsFor ledger state targets reason =
    [ ReversalWithdrawn i reason
    | i <- targets
    , Just entry <- [findEntry i ledger]
    , isJust (reversalPlan entry)
    , not (isReversalWithdrawn i state)
    ]


{- | 費用配賦の下書きを作る（6.24.6、MG14・MG15）。

配賦元の金額は、その期間に確定した仕訳のうち配賦元の科目・割当に
一致する明細の借方−貸方。配賦先へ借方、配賦元へ貸方の下書きを
作り、確定は利用者が行う。同じ規則・同じ期間の下書き・確定が
既にあれば作らない（やり直しは前の配賦を取り消してから）。
-}
draftAllocation
    :: ManagementContext
    -> EntryId
    -> AllocationId
    -> PeriodKey
    -> Day
    -> [BasisValue]
    -> ManagementState
    -> Either [ManagementError] (JournalEvent, AllocationResult)
draftAllocation ctx newEntry i period day basisValues state =
    case findAllocation i state of
        Nothing -> Left [AllocationNotFound i]
        Just rule -> case allocationVersionAt day rule of
            Nothing -> Left [AllocationVersionNotFound i day]
            Just version ->
                case existingAllocationEntry ctx i period of
                    Just existing ->
                        Left [AllocationAlreadyDrafted i period existing]
                    Nothing ->
                        let
                            amount = sourceAmount ctx state version period
                        in
                            if amount <= 0
                                then Left [AllocationSourceNotPositive amount]
                                else do
                                    result <-
                                        calculateAllocation rule day period amount basisValues
                                    event <- allocationDraft ctx newEntry version day result
                                    pure (event, result)


sourceAmount
    :: ManagementContext -> ManagementState -> AllocationVersion -> PeriodKey -> Integer
sourceAmount ctx state version period =
    sum
        [ signed line
        | entry <- findPostedEntries (managementLedger ctx)
        , periodKeyOfDay (accountingDate entry) == period
        , line <- journalLines entry
        , lineAccount line == avSourceAccount version
        , effectiveTags state entry line == avSourceTags version
        ]
    where
        signed line =
            let
                minorAmount = minor (toMoney (lineAmount line))
            in
                case lineSide line of
                    Account.Debit -> minorAmount
                    Account.Credit -> negate minorAmount


existingAllocationEntry :: ManagementContext -> AllocationId -> PeriodKey -> Maybe EntryId
existingAllocationEntry ctx i period =
    entryId
        <$> Map.lookup
            ()
            ( standingEntries
                (\o -> if o == FromAllocation i period then Just () else Nothing)
                (managementLedger ctx)
            )


allocationDraft
    :: ManagementContext
    -> EntryId
    -> AllocationVersion
    -> Day
    -> AllocationResult
    -> Either [ManagementError] JournalEvent
allocationDraft _ newEntry version day result =
    case traverse positiveOf (filter ((> 0) . alAmount) (arLines result)) of
        Left errors -> Left errors
        Right debitLines ->
            case mkPositive (Money JPY (arSourceAmount result)) of
                Left _ -> Left [AllocationSourceNotPositive (arSourceAmount result)]
                Right creditAmount ->
                    let
                        creditLine =
                            LineInput {
                                liAccount = avSourceAccount version
                                , liSubaccount = Nothing
                                , liSide = Account.Credit
                                , liAmount = creditAmount
                                , liCounterparty = Nothing
                                , liDueDate = Nothing
                                , liMemo = Nothing
                                , liResource = Nothing
                                , liTags = avSourceTags version
                                }
                        input =
                            DraftInput {
                                diKind = Regular
                                , diDate = day
                                , diDescription = "費用配賦"
                                , diLines = debitLines <> [creditLine]
                                , diOrigin = FromAllocation (arRule result) (arPeriod result)
                                , diPostingKey =
                                    Just (allocationPostingKey (arRule result) (arPeriod result))
                                , diReversal = Nothing
                                }
                    in
                        either
                            (Left . pure . DraftRejected)
                            (Right . JournalDrafted)
                            (createDraftEntry newEntry input)
    where
        positiveOf line =
            case mkPositive (Money JPY (alAmount line)) of
                Left _ -> Left [AllocationSourceNotPositive (alAmount line)]
                Right amount ->
                    Right
                        LineInput {
                            liAccount = case avPresentation version of
                                SameLineAllocation -> avSourceAccount version
                                ReclassifyAllocation account -> account
                            , liSubaccount = Nothing
                            , liSide = Account.Debit
                            , liAmount = amount
                            , liCounterparty = Nothing
                            , liDueDate = Nothing
                            , liMemo = Nothing
                            , liResource = Nothing
                            , liTags = alTarget line
                            }
