-- | 分析軸の値の追加（FR-MGT-001、MG3）。
module Application.Command.Management.AddDimensionValue (addDimensionValue) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.AddDimensionValue
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDimensionValueIn, resolveDimension)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (DimensionValue (..), ManagementCommand (AddDimensionValue))


addDimensionValue
    :: CommandEnv
    -> BookState
    -> AddDimensionValueRequest
    -> Either AppError (Committed AddDimensionValueResponse)
addDimensionValue env state request = do
    dimension <- requested (resolved (resolveDimension (bookManagement state) (avDimension request)))
    let
        value = DimensionValue (freshId 1 env) (avCode request) (avName request) (avFrom request) (avTo request)
    committed <- commitCommands env state (WriteManagement (AddDimensionValue dimension value) :| [])
    pure
        ( respond
            committed
            (\s -> AddDimensionValueResponse (displayDimensionValueIn (bookManagement s) (valueId value)))
        )
