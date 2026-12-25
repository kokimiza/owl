-- | 消込と照合の構文。
module Interface.Cli.Operation.Clearing
    ( clearOperation
    , reconcileOperation
    )
where

import Control.Monad (guard)
import Data.Maybe (isJust)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Application.Port.Clearing.CancelClearing (CancelClearingRequest (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingRequest (..))
import Application.Port.Clearing.RecordClearing (AllocationRequest (..), ClearingRequest (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationRequest (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceRequest (..))
import Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Application.Port.Reconciliation.StartReconciliation
    ( StartReconciliationRequest (..)
    , StatementBalanceRequest (..)
    )
import Application.Port.Reconciliation.UnpairItems (UnpairItemsRequest (..))
import Domain.Reconciliation (DifferenceKind (..))
import Interface.Cli.Args
import Interface.Cli.Operation.Type


{- | @owl clear <科目> --date <日> --to <発生明細>:<解消明細>=<金額> …@ / @cancel <CLR> --reason@ /
@correct <CLR> <科目> --date --to … --reason@（FR-CLR-*）
-}
clearOperation :: [String] -> Maybe (FilePath, Operation)
clearOperation args = do
    (book, a) <- parsed [] ["--to"] ["--date", "--memo", "--reason"] args
    let
        content account = do
            allocations <- traverse allocation (many "--to" a)
            guard (not (null allocations))
            on <- day "--date" a
            pure (ClearingRequest (T.pack account) on allocations (text "--memo" a))
    fmap (book,) $ case positional a of
        ["cancel", clearing] ->
            OnSettlement . CancelClearingOp . CancelClearingRequest (T.pack clearing) <$> required "--reason" a
        ["correct", clearing, account] ->
            OnSettlement . CorrectClearingOp
                <$> (CorrectClearingRequest (T.pack clearing) <$> content account <*> required "--reason" a)
        [account] -> OnSettlement . RecordClearingOp <$> content account
        _ -> Nothing
    where
        allocation t = do
            let
                (pair, amount) = T.breakOn "=" t
                (origination, resolution) = T.breakOn ":" pair
            value <- T.stripPrefix "=" amount >>= readMaybe . T.unpack
            r <- T.stripPrefix ":" resolution
            guard (not (T.null origination) && not (T.null r))
            pure (AllocationRequest origination r value)


-- | @owl reconcile start|pair|unpair|justify|confirm@（FR-REC-*）
reconcileOperation :: [String] -> Maybe (FilePath, Operation)
reconcileOperation args = do
    (book, a) <-
        parsed
            []
            ["--import"]
            [ "--from"
            , "--until"
            , "--balance"
            , "--balance-date"
            , "--balance-evidence"
            , "--replaces"
            , "--reason"
            , "--kind"
            ]
            args
    fmap (book,) $ case positional a of
        ["start", account] -> do
            coverage <- (,) <$> day "--from" a <*> day "--until" a
            balance <- case (lookup "--balance" (valued a), isJust (lookup "--balance-date" (valued a))) of
                (Nothing, False) | Nothing <- text "--balance-evidence" a -> Just Nothing
                _ ->
                    Just
                        <$> ( StatementBalanceRequest
                                <$> day "--balance-date" a
                                <*> number "--balance" a
                                <*> required "--balance-evidence" a
                            )
            pure
                ( OnSettlement
                    ( StartReconciliationOp
                        ( StartReconciliationRequest
                            (T.pack account)
                            (many "--import" a)
                            coverage
                            balance
                            (text "--replaces" a)
                        )
                    )
                )
        ["pair", reconciliation, observation, line] ->
            Just
                ( OnSettlement
                    ( PairItemsOp
                        (PairItemsRequest (T.pack reconciliation) (T.pack observation) (T.pack line) (text "--reason" a))
                    )
                )
        ["unpair", reconciliation, observation] ->
            OnSettlement . UnpairItemsOp . UnpairItemsRequest (T.pack reconciliation) (T.pack observation)
                <$> required "--reason" a
        ["justify", reconciliation, item] -> do
            kind <-
                lookup "--kind" (valued a)
                    >>= (`lookup` [("timing", TimingDifference), ("external", ExternalError), ("other", OtherDifference)])
            OnSettlement
                . JustifyDifferenceOp
                . JustifyDifferenceRequest (T.pack reconciliation) (T.pack item) kind
                <$> required "--reason" a
        ["confirm", reconciliation] ->
            Just (OnSettlement (ConfirmReconciliationOp (ConfirmReconciliationRequest (T.pack reconciliation))))
        _ -> Nothing
