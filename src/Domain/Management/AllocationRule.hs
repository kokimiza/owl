-- | 費用配賦の規則とその版（設計書 6.24.6）。
module Domain.Management.AllocationRule
    ( AllocationRule
    , allocationId
    , allocationVersions
    , AllocationVersion (..)
    , BasisKind (..)
    , AllocationPresentation (..)
    , mkAllocationRule
    , earliestAllocationVersion
    , allocationVersionAt
    , withAllocationVersion
    , validateVersion
    , validateNewVersion
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (AccountId)
import Domain.Management.Error
import Domain.Management.Tags
import Domain.Shared.Text (isBlank)
import Domain.Shared.Validation (Validation, check, failure)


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
    | ReclassifyAllocation AccountId
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 配賦規則の版。名前は画面で規則を識別する業務語。
data AllocationVersion = AllocationVersion {
    avName :: Text
    , avEffectiveFrom :: Day
    , avSourceAccount :: AccountId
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


-- | 配賦規則を作る（最初の版と、後から加える版から。状態への登録は 'AdoptAllocationVersion'）。
mkAllocationRule :: AllocationId -> NonEmpty AllocationVersion -> AllocationRule
mkAllocationRule i (initial :| rest) = foldl' (flip withAllocationVersion) (AllocationRule i initial Map.empty) rest


-- | その日に有効な配賦規則の版。
allocationVersionAt :: Day -> AllocationRule -> Maybe AllocationVersion
allocationVersionAt day rule =
    snd <$> Map.lookupLE day (allocationVersions rule)


validateVersion :: AllocationVersion -> Validation [ManagementError] ()
validateVersion version =
    check (not (isBlank (avName version))) BlankAllocationName
        *> traverse_ (failure . pure . DuplicateAllocationTarget) (filter isRepeated targets)
        *> check isBasisNamed BlankBasisKind
    where
        targets = toList (avTargets version)
        times = Map.fromListWith (+) [(target, 1 :: Int) | target <- targets]
        isRepeated target = Map.findWithDefault 0 target times > 1
        isBasisNamed = case avBasis version of
            CustomBasis name -> not (isBlank name)
            _ -> True


-- | 同じ適用開始日の版は、一つだけ持てる。
validateNewVersion :: AllocationVersion -> AllocationRule -> Validation [ManagementError] ()
validateNewVersion version rule =
    check
        (Map.notMember (avEffectiveFrom version) (allocationVersions rule))
        (AllocationVersionExists (allocationId rule) (avEffectiveFrom version))
