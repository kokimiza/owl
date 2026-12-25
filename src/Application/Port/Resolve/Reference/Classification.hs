-- | 分析軸・その値・部門の参照と表示形式（UX-015、FR-MGT-001・002）。
module Application.Port.Resolve.Reference.Classification
    ( dimensionIds
    , dimensionValueIds
    , departmentIds
    , resolveDimension
    , resolveDimensionValue
    , displayDimensionIn
    , displayDimensionValueIn
    , displayDepartmentIn
    )
where

import Data.Proxy (Proxy (..))
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Port.Resolve.Error
import Application.Port.Resolve.Reference.Among
import Domain.Management
    ( DimensionValue (..)
    , ManagementState
    , departmentId
    , dimensionId
    , dimensionName
    , dimensionValues
    , findAllDepartments
    , findAllDimensions
    , findDimension
    )
import Domain.Management.Tags (DepartmentId, DimensionId, DimensionValueId)
import Domain.Shared.Id (HasPrefix (..), Id)
import Domain.Shared.IdResolution (displayIdAmong)


dimensionIds :: ManagementState -> [DimensionId]
dimensionIds = map dimensionId . findAllDimensions


-- | 値の短縮 ID は、軸をまたいで一意にする（軸を添えずに示すことがあるため）。
dimensionValueIds :: ManagementState -> [DimensionValueId]
dimensionValueIds = concatMap (Map.keys . dimensionValues) . findAllDimensions


departmentIds :: ManagementState -> [DepartmentId]
departmentIds = map departmentId . findAllDepartments


-- | 分析軸は、名前か短縮 ID で指定する。
resolveDimension :: ManagementState -> Text -> Either [RequestError] DimensionId
resolveDimension state raw =
    namedOr
        (dimensionIds state)
        [dimensionId d | d <- findAllDimensions state, T.strip (dimensionName d) == T.strip raw]
        raw


-- | 軸の値は、その軸の中のコード・名称か短縮 ID で指定する。
resolveDimensionValue
    :: ManagementState -> DimensionId -> Text -> Either [RequestError] DimensionValueId
resolveDimensionValue state dimension raw =
    namedOr
        (map valueId values)
        [valueId v | v <- values, T.strip raw `elem` map T.strip [valueCode v, valueName v]]
        raw
    where
        values = foldMap (Map.elems . dimensionValues) (findDimension dimension state)


-- | 名前の合うものが一つならそれを、なければ短縮 ID として、複数あれば曖昧として拒否する。
namedOr :: forall k. HasPrefix k => [Id k] -> [Id k] -> Text -> Either [RequestError] (Id k)
namedOr known found raw = case found of
    [one] -> Right one
    []
        | prefix (Proxy @k) `T.isPrefixOf` T.toUpper text -> resolveAmong known text
        | otherwise -> Left [UnknownReference text]
    many -> Left [AmbiguousReference text (map (displayIdAmong known) many)]
    where
        text = T.strip raw


displayDimensionIn :: ManagementState -> DimensionId -> Text
displayDimensionIn = displayIdAmong . dimensionIds


displayDimensionValueIn :: ManagementState -> DimensionValueId -> Text
displayDimensionValueIn = displayIdAmong . dimensionValueIds


displayDepartmentIn :: ManagementState -> DepartmentId -> Text
displayDepartmentIn = displayIdAmong . departmentIds
