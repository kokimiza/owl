-- | 部門の登録（FR-MGT-002）。
module Application.Command.Management.RegisterDepartment (registerDepartment) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.RegisterDepartment
import Application.Port.Resolve.Reference (displayDepartmentIn)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (DepartmentInput (..), ManagementCommand (RegisterDepartment))


registerDepartment
    :: CommandEnv
    -> BookState
    -> RegisterDepartmentRequest
    -> Either AppError (Committed RegisterDepartmentResponse)
registerDepartment env state request = do
    let
        department = freshId 1 env
        input = DepartmentInput (dpCode request) (dpName request) (dpOpenedOn request)
    committed <- commitCommands env state (WriteManagement (RegisterDepartment department input) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterDepartmentResponse (displayDepartmentIn (bookManagement s) department))
        )
