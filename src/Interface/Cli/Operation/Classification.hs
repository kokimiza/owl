-- | 分析軸と部門の構文。
module Interface.Cli.Operation.Classification
    ( dimensionOperation
    , departmentOperation
    )
where

import Control.Monad (guard)
import Data.Text (Text)

import Data.Text qualified as T

import Application.Port.Chart.RequireAxis (RequireAxisRequest (..))
import Application.Port.Management.AddDimensionValue (AddDimensionValueRequest (..))
import Application.Port.Management.AdoptHierarchy (AdoptHierarchyRequest (..))
import Application.Port.Management.ChangeDimensionValue (ChangeDimensionValueRequest (..))
import Application.Port.Management.CloseDepartment (CloseDepartmentRequest (..))
import Application.Port.Management.DeactivateDimension (DeactivateDimensionRequest (..))
import Application.Port.Management.RegisterDepartment (RegisterDepartmentRequest (..))
import Application.Port.Management.RegisterDimension (RegisterDimensionRequest (..))
import Application.Port.Management.RetagLine (RetagLineRequest (..))
import Application.Port.Resolve.Input (AxisRequest (..), TagRequest (..))
import Interface.Catalog.Token (axisRequirementTokens)
import Interface.Cli.Args
import Interface.Cli.Operation.Type
import Interface.Cli.Operation.Word (assignment)
import Interface.Controller.Management.LineTag (axisRequestOf)


-- | @owl dim add|value add|value change|stop|require|retag …@（FR-MGT-001）。
dimensionOperation :: [String] -> Maybe (FilePath, Operation)
dimensionOperation = \case
    "add" : args -> do
        (book, a) <- parsed [] [] [] args
        [name] <- Just (positional a)
        classified book (RegisterDimensionOp (RegisterDimensionRequest (T.pack name)))
    "value" : "add" : args -> do
        (book, a) <- parsed [] [] ["--code", "--name", "--from", "--to"] args
        [dimension] <- Just (positional a)
        request <-
            AddDimensionValueRequest (T.pack dimension)
                <$> required "--code" a
                <*> required "--name" a
                <*> day "--from" a
                <*> optionalDay "--to" a
        classified book (AddDimensionValueOp request)
    "value" : "change" : args -> do
        (book, a) <- parsed ["--no-end"] [] ["--code", "--name", "--from", "--to", "--reason"] args
        [dimension, value] <- Just (positional a)
        end <- optionalDay "--to" a
        ends <- case (end, flag "--no-end" a) of
            (Just _, True) -> Nothing
            (Nothing, True) -> Just (Just Nothing)
            (given, False) -> Just (Just <$> given)
        from <- optionalDay "--from" a
        reason <- required "--reason" a
        let
            request =
                ChangeDimensionValueRequest
                    (T.pack dimension)
                    (T.pack value)
                    (text "--code" a)
                    (text "--name" a)
                    from
                    ends
                    reason
        guard (any (`elem` map fst (valued a)) ["--code", "--name", "--from", "--to"] || flag "--no-end" a)
        classified book (ChangeDimensionValueOp request)
    "stop" : args -> do
        (book, a) <- parsed [] [] ["--reason"] args
        [dimension] <- Just (positional a)
        required "--reason" a
            >>= classified book . DeactivateDimensionOp . DeactivateDimensionRequest (T.pack dimension)
    "require" : args -> do
        (book, a) <- parsed [] [] ["--reason"] args
        [account, axis, word] <- Just (map T.pack (positional a))
        requirement <- lookup word axisRequirementTokens
        required "--reason" a
            >>= classified book . RequireAxisOp . RequireAxisRequest account (axisRequestOf axis) requirement
    "retag" : args -> do
        (book, a) <- parsed [] ["--dim", "--clear"] ["--office", "--dept", "--reason"] args
        [line] <- Just (positional a)
        custom <- traverse assignment (many "--dim" a)
        let
            assigned =
                [TagRequest OfficeAxisRequest v | Just v <- [text "--office" a]]
                    <> [TagRequest DepartmentAxisRequest v | Just v <- [text "--dept" a]]
                    <> [TagRequest (DimensionAxisRequest axis) v | (axis, v) <- custom]
            cleared = map axisRequestOf (many "--clear" a)
        guard (not (null assigned) || not (null cleared))
        guard (all (`notElem` cleared) (map tagAxis assigned))
        required "--reason" a
            >>= classified book . RetagLineOp . RetagLineRequest (T.pack line) assigned cleared
    _ -> Nothing


-- | @owl dept add|close|hierarchy adopt …@（FR-MGT-002）。
departmentOperation :: [String] -> Maybe (FilePath, Operation)
departmentOperation = \case
    "add" : args -> do
        (book, a) <- parsed [] [] ["--code", "--name", "--from"] args
        guard (null (positional a))
        request <-
            RegisterDepartmentRequest <$> required "--code" a <*> required "--name" a <*> day "--from" a
        classified book (RegisterDepartmentOp request)
    "close" : args -> do
        (book, a) <- parsed [] [] ["--on", "--reason"] args
        [department] <- Just (positional a)
        request <- CloseDepartmentRequest (T.pack department) <$> day "--on" a <*> required "--reason" a
        classified book (CloseDepartmentOp request)
    "hierarchy" : "adopt" : args -> do
        (book, a) <- parsed [] ["--parent", "--top"] ["--from", "--reason"] args
        guard (null (positional a))
        under <- traverse assignment (many "--parent" a)
        let
            placed =
                [(department, Just parent) | (department, parent) <- under] <> [(d, Nothing) | d <- many "--top" a]
        guard (not (null placed))
        request <-
            AdoptHierarchyRequest
                <$> day "--from" a
                <*> pure (placed :: [(Text, Maybe Text)])
                <*> required "--reason" a
        classified book (AdoptHierarchyOp request)
    _ -> Nothing


classified :: FilePath -> ClassificationOperation -> Maybe (FilePath, Operation)
classified book operation = Just (book, OnClassification operation)
