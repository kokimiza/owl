-- | 分析軸の使用停止（FR-MGT-001、MG3）。過去の割当と集計は残る。
module Application.Command.Management.DeactivateDimension (deactivateDimension) where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.DeactivateDimension
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDimensionIn, resolveDimension)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management (ManagementCommand (DeactivateDimension))


deactivateDimension
    :: CommandEnv
    -> BookState
    -> DeactivateDimensionRequest
    -> Either AppError (Committed DeactivateDimensionResponse)
deactivateDimension env state request = do
    (dimension, reason) <-
        requested
            ( (,)
                <$> resolved (resolveDimension (bookManagement state) (ddDimension request))
                <*> resolved (resolveReason "reason" (ddReason request))
            )
    committed <- commitCommands env state (WriteManagement (DeactivateDimension dimension reason) :| [])
    pure
        ( respond
            committed
            (\s -> DeactivateDimensionResponse (displayDimensionIn (bookManagement s) dimension))
        )
