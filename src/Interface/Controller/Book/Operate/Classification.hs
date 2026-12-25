-- | 分析軸と部門の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Classification (classificationWrite) where

import Application.Command.Chart.RequireAxis (requireAxis)
import Application.Command.Management.AddDimensionValue (addDimensionValue)
import Application.Command.Management.AdoptHierarchy (adoptHierarchy)
import Application.Command.Management.ChangeDimensionValue (changeDimensionValue)
import Application.Command.Management.CloseDepartment (closeDepartment)
import Application.Command.Management.DeactivateDimension (deactivateDimension)
import Application.Command.Management.RegisterDepartment (registerDepartment)
import Application.Command.Management.RegisterDimension (registerDimension)
import Application.Command.Management.RetagLine (retagLine)
import Application.Port.Chart.RequireAxis (responseAxisAccount)
import Application.Port.Management.AddDimensionValue (responseAddedValue)
import Application.Port.Management.AdoptHierarchy (responseHierarchy)
import Application.Port.Management.ChangeDimensionValue (responseChangedValue)
import Application.Port.Management.CloseDepartment (responseClosedDepartment)
import Application.Port.Management.DeactivateDimension (responseDeactivatedDimension)
import Application.Port.Management.RegisterDepartment (responseDepartment)
import Application.Port.Management.RegisterDimension (responseDimension)
import Application.Port.Management.RetagLine (responseRetaggedLine)
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Classification
import Interface.Controller.Book.Operate.Write


classificationWrite :: ClassificationOperation -> Write
classificationWrite = \case
    RegisterDimensionOp r -> Write (with registerDimension r) DimensionAdded (pure . responseDimension) none
    AddDimensionValueOp r ->
        Write (with addDimensionValue r) DimensionValueRecorded (pure . responseAddedValue) none
    ChangeDimensionValueOp r ->
        Write (with changeDimensionValue r) DimensionValueRevised (pure . responseChangedValue) none
    DeactivateDimensionOp r ->
        Write (with deactivateDimension r) DimensionStopped (pure . responseDeactivatedDimension) none
    RequireAxisOp r -> Write (with requireAxis r) AxisRequirementRecorded (pure . responseAxisAccount) none
    RetagLineOp r -> Write (with retagLine r) LineRetagged (pure . responseRetaggedLine) none
    RegisterDepartmentOp r -> Write (with registerDepartment r) DepartmentAdded (pure . responseDepartment) none
    CloseDepartmentOp r -> Write (with closeDepartment r) DepartmentShut (pure . responseClosedDepartment) none
    AdoptHierarchyOp r -> Write (with adoptHierarchy r) HierarchyAdopted (pure . responseHierarchy) none
