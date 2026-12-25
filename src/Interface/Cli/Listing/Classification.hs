-- | 分析軸と部門の照会の構文（設計書 11.2）。
module Interface.Cli.Listing.Classification
    ( dimensions
    , departments
    )
where

import Control.Monad (guard)
import Data.List (isPrefixOf)

import Data.Text qualified as T

import Interface.Cli.Args
import Interface.Cli.Listing.Syntax (bare)
import Interface.Cli.Listing.Type
import Interface.Controller.Management.LineTag (axisRequestOf)


-- | 分析軸の照会。ほかの語なら、記録する操作として読む。
dimensions :: [String] -> Maybe (Maybe (FilePath, Listing))
dimensions = \case
    "list" : rest -> Just (bare DimensionList rest)
    "show" : rest -> Just do
        (book, a) <- parsed [] [] totalsOptions rest
        [axis] <- Just (positional a)
        (book,) . DimensionTotals (axisRequestOf (T.pack axis)) <$> totalsOf a
    rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (bare DimensionList rest)
    _ -> Nothing


-- | 部門の照会。ほかの語なら、記録する操作として読む。
departments :: [String] -> Maybe (Maybe (FilePath, Listing))
departments = \case
    "tree" : rest -> Just (tree rest)
    "show" : rest -> Just do
        (book, a) <- parsed ["--by-office"] [] ("--restate" : totalsOptions) rest
        guard (null (positional a))
        restated <- optionalDay "--restate" a
        breakdown <- case (flag "--by-office" a, restated) of
            (True, Just _) -> Nothing
            (True, Nothing) -> Just ByOfficeAndDepartment
            (False, on) -> Just (ByHierarchy on)
        (book,) . DepartmentTotals breakdown <$> totalsOf a
    rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (tree rest)
    _ -> Nothing
    where
        tree rest = do
            (book, a) <- parsed [] [] ["--as-of"] rest
            guard (null (positional a))
            (book,) . DepartmentTree <$> optionalDay "--as-of" a


totalsOptions :: [String]
totalsOptions = ["--account", "--from", "--to", "--at"]


totalsOf :: Args -> Maybe TotalsQuery
totalsOf a = do
    account <- required "--account" a
    (from, to) <- dayRange "--from" "--to" a
    pure (TotalsQuery account from to (text "--at" a))
