-- | 部門階層の版（設計書 6.24.2、MG6・MG7）。
module Domain.Management.Hierarchy
    ( HierarchyVersion (..)
    , validateParents
    , departmentAncestors
    , isLeafIn
    )
where

import Data.Data (Data)
import Data.Foldable (toList, traverse_)
import Data.List (unfoldr)
import Data.Map.Strict (Map)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Management.Error
import Domain.Management.Tags (DepartmentId)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation (Validation, failure)


-- | 部門階層の版（MG6）。適用開始日ごとに持ち、過去の版は変えない。
data HierarchyVersion = HierarchyVersion {
    hierarchyEffectiveFrom :: Day
    , hierarchyParents :: Map DepartmentId (Maybe DepartmentId)
    , hierarchyReason :: Reason
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 登録済みの部門だけを、一度ずつ、循環なく並べているか。
validateParents
    :: (DepartmentId -> Bool) -> [(DepartmentId, Maybe DepartmentId)] -> Validation [ManagementError] ()
validateParents isRegistered parents =
    rejectAll
        HierarchyUnknownDepartment
        [ department
        | (department, parent) <- parents
        , mentioned <- department : toList parent
        , not (isRegistered mentioned)
        ]
        *> rejectAll
            HierarchyDuplicateDepartment
            ( Map.keys
                (Map.filter (> 1) (Map.fromListWith (+) [(department, 1 :: Int) | (department, _) <- parents]))
            )
        *> rejectAll HierarchyCycle [department | (department, _) <- parents, isOnCycle department]
    where
        rejectAll toError = traverse_ (failure . pure . toError)
        parentOf = Map.fromList parents
        -- 循環がなければ、部門の数だけたどる前に根に着く
        isOnCycle = (> Map.size parentOf) . length . take (Map.size parentOf + 1) . chainOf parentOf


-- | 親から根の順の並び（循環があれば終わらない）。
chainOf :: Map DepartmentId (Maybe DepartmentId) -> DepartmentId -> [DepartmentId]
chainOf parentOf = unfoldr \department -> do
    parent <- Map.findWithDefault Nothing department parentOf
    pure (parent, parent)


-- | 部門の祖先（親から根の順）。
departmentAncestors :: HierarchyVersion -> DepartmentId -> [DepartmentId]
departmentAncestors version department = takeWhileNew Set.empty (chainOf (hierarchyParents version) department)
    where
        takeWhileNew _ [] = []
        takeWhileNew seen (parent : rest)
            | parent `Set.member` seen = []
            | otherwise = parent : takeWhileNew (Set.insert parent seen) rest


-- | その版の末端か（MG7）。版にない部門は末端でない。
isLeafIn :: HierarchyVersion -> DepartmentId -> Bool
isLeafIn version department =
    Map.member department parents && Just department `notElem` parents
    where
        parents = hierarchyParents version
