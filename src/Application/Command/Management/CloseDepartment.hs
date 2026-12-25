-- | 部門の閉鎖（FR-MGT-002、MG7）。閉鎖の日までの割当と集計は残る。
module Application.Command.Management.CloseDepartment (closeDepartment) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.CloseDepartment
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDepartmentIn)
import Application.Port.Resolve.Value (resolveDepartment, resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (CloseDepartment))


closeDepartment
    :: CommandEnv
    -> BookState
    -> CloseDepartmentRequest
    -> Either AppError (Committed CloseDepartmentResponse)
closeDepartment env state request = do
    (department, reason) <-
        requested
            ( (,)
                <$> resolved (resolveDepartment (bookManagement state) (cdDepartment request))
                <*> resolved (resolveReason "reason" (cdReason request))
            )
    committed <-
        commitCommands env state (WriteManagement (CloseDepartment department (cdOn request) reason) :| [])
    pure
        ( respond
            committed
            (\s -> CloseDepartmentResponse (displayDepartmentIn (bookManagement s) department))
        )
