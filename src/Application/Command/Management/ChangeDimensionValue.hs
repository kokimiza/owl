-- | 分析軸の値の変更（FR-MGT-001）。過去の割当は同じ値を指したまま。
module Application.Command.Management.ChangeDimensionValue (changeDimensionValue) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Management.ChangeDimensionValue
import Application.Port.Resolve.Error (RequestError (UnknownReference), resolved)
import Application.Port.Resolve.Reference
    ( displayDimensionValueIn
    , resolveDimension
    , resolveDimensionValue
    )
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookManagement)
import Domain.Management
    ( DimensionValue (..)
    , ManagementCommand (ChangeDimensionValue)
    , dimensionValues
    , findDimension
    )


changeDimensionValue
    :: CommandEnv
    -> BookState
    -> ChangeDimensionValueRequest
    -> Either AppError (Committed ChangeDimensionValueResponse)
changeDimensionValue env state request = do
    (dimension, value, reason) <-
        requested
            ( (\(d, v) reason -> (d, v, reason))
                <$> resolved
                    ( do
                        d <- resolveDimension management (cvDimension request)
                        (d,) <$> resolveDimensionValue management d (cvValue request)
                    )
                <*> resolved (resolveReason "reason" (cvReason request))
            )
    let
        changed =
            [ v {
                valueCode = fromMaybe (valueCode v) (cvCode request)
                , valueName = fromMaybe (valueName v) (cvName request)
                , validFrom = fromMaybe (validFrom v) (cvFrom request)
                , validTo = fromMaybe (validTo v) (cvTo request)
                }
            | v <- foldMap (toList . Map.lookup value . dimensionValues) (findDimension dimension management)
            ]
    command <- case changed of
        [v] -> Right (ChangeDimensionValue dimension v reason)
        _ -> Left (InvalidRequest [UnknownReference (cvValue request)])
    committed <- commitCommands env state (WriteManagement command :| [])
    pure
        ( respond
            committed
            (\s -> ChangeDimensionValueResponse (displayDimensionValueIn (bookManagement s) value))
        )
    where
        management = bookManagement state
