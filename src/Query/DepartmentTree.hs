-- | ある日の部門の並び：上の部門の下に、下の部門をコードの順に置く（FR-MGT-002、設計書 6.24.2）。
module Query.DepartmentTree
    ( DepartmentRow (..)
    , DepartmentPlace (..)
    , departmentTree
    )
where

import Data.List (sortOn)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Management
import Domain.Management.Tags (DepartmentId)


-- | 階層の中の位置。
data DepartmentPlace
    = -- | 適用中の階層での、上からの深さと上の部門
      PlacedAt Int (Maybe DepartmentId)
    | -- | 適用中の階層がないので、すべての部門が並ぶ
      NoHierarchyYet
    | -- | 適用中の階層に入っていない（明細に使えない）
      OutOfHierarchy
    deriving stock (Eq, Show)


data DepartmentRow = DepartmentRow {
    departmentRowOf :: Department
    , departmentRowPlace :: DepartmentPlace
    }
    deriving stock (Eq, Show)


-- | 階層に入っていない部門は最後に置く。
departmentTree :: Day -> ManagementState -> [DepartmentRow]
departmentTree day state = case hierarchyAt day state of
    Nothing -> map (`DepartmentRow` NoHierarchyYet) everyone
    Just version ->
        let
            parents = hierarchyParents version
            parentOf d = Map.lookup (departmentId d) parents
            under depth parent =
                concat
                    [ DepartmentRow d (PlacedAt depth parent) : under (depth + 1) (Just (departmentId d))
                    | d <- everyone
                    , parentOf d == Just parent
                    ]
        in
            under 0 Nothing <> [DepartmentRow d OutOfHierarchy | d <- everyone, parentOf d == Nothing]
    where
        everyone = sortOn (departmentCode . departmentContent) (findAllDepartments state)
