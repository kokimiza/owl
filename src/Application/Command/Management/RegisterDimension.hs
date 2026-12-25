-- | 分析軸の登録（FR-MGT-001）。値は登録した後に加える。
module Application.Command.Management.RegisterDimension (registerDimension) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.RegisterDimension
import Application.Port.Resolve.Reference (displayDimensionIn)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (RegisterDimension))


registerDimension
    :: CommandEnv
    -> BookState
    -> RegisterDimensionRequest
    -> Either AppError (Committed RegisterDimensionResponse)
registerDimension env state request = do
    let
        dimension = freshId 1 env
    committed <-
        commitCommands env state (WriteManagement (RegisterDimension dimension (rdName request)) :| [])
    pure
        ( respond
            committed
            (\s -> RegisterDimensionResponse (displayDimensionIn (bookManagement s) dimension))
        )
