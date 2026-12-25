-- | 消込と照合の操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Settlement (SettlementOperation (..)) where

import Application.Port.Clearing.CancelClearing (CancelClearingRequest (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingRequest (..))
import Application.Port.Clearing.RecordClearing (ClearingRequest (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationRequest (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceRequest (..))
import Application.Port.Reconciliation.PairItems (PairItemsRequest (..))
import Application.Port.Reconciliation.StartReconciliation (StartReconciliationRequest (..))
import Application.Port.Reconciliation.UnpairItems (UnpairItemsRequest (..))


data SettlementOperation
    = RecordClearingOp ClearingRequest
    | CancelClearingOp CancelClearingRequest
    | CorrectClearingOp CorrectClearingRequest
    | StartReconciliationOp StartReconciliationRequest
    | PairItemsOp PairItemsRequest
    | UnpairItemsOp UnpairItemsRequest
    | JustifyDifferenceOp JustifyDifferenceRequest
    | ConfirmReconciliationOp ConfirmReconciliationRequest
    deriving stock (Eq, Show)
