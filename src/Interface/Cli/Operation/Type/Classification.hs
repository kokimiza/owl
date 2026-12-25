-- | 分析軸と部門の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Classification (ClassificationOperation (..)) where

import Application.Port.Chart.RequireAxis (RequireAxisRequest (..))
import Application.Port.Management.AddDimensionValue (AddDimensionValueRequest (..))
import Application.Port.Management.AdoptHierarchy (AdoptHierarchyRequest (..))
import Application.Port.Management.ChangeDimensionValue (ChangeDimensionValueRequest (..))
import Application.Port.Management.CloseDepartment (CloseDepartmentRequest (..))
import Application.Port.Management.DeactivateDimension (DeactivateDimensionRequest (..))
import Application.Port.Management.RegisterDepartment (RegisterDepartmentRequest (..))
import Application.Port.Management.RegisterDimension (RegisterDimensionRequest (..))
import Application.Port.Management.RetagLine (RetagLineRequest (..))


data ClassificationOperation
    = RegisterDimensionOp RegisterDimensionRequest
    | AddDimensionValueOp AddDimensionValueRequest
    | ChangeDimensionValueOp ChangeDimensionValueRequest
    | DeactivateDimensionOp DeactivateDimensionRequest
    | RequireAxisOp RequireAxisRequest
    | RetagLineOp RetagLineRequest
    | RegisterDepartmentOp RegisterDepartmentRequest
    | CloseDepartmentOp CloseDepartmentRequest
    | AdoptHierarchyOp AdoptHierarchyRequest
    deriving stock (Eq, Show)
