-- | 消込と照合の操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Settlement (settlementWrite) where

import Application.Command.Clearing.CancelClearing (cancelClearing)
import Application.Command.Clearing.CorrectClearing (correctClearing)
import Application.Command.Clearing.RecordClearing (recordClearing)
import Application.Command.Reconciliation.ConfirmReconciliation (confirmReconciliation)
import Application.Command.Reconciliation.JustifyDifference (justifyDifference)
import Application.Command.Reconciliation.PairItems (pairItems)
import Application.Command.Reconciliation.StartReconciliation (startReconciliation)
import Application.Command.Reconciliation.UnpairItems (unpairItems)
import Application.Port.Clearing.CancelClearing (CancelClearingResponse (..))
import Application.Port.Clearing.CorrectClearing (CorrectClearingResponse (..))
import Application.Port.Clearing.RecordClearing (RecordClearingResponse (..))
import Application.Port.Reconciliation.ConfirmReconciliation (ConfirmReconciliationResponse (..))
import Application.Port.Reconciliation.JustifyDifference (JustifyDifferenceResponse (..))
import Application.Port.Reconciliation.PairItems (PairItemsResponse (..))
import Application.Port.Reconciliation.StartReconciliation (StartReconciliationResponse (..))
import Application.Port.Reconciliation.UnpairItems (UnpairItemsResponse (..))
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Cli.Operation.Type.Settlement
import Interface.Controller.Book.Operate.Write


settlementWrite :: SettlementOperation -> Write
settlementWrite = \case
    RecordClearingOp r -> Write (with recordClearing r) Cleared (pure . responseClearing) none
    CancelClearingOp r -> Write (with cancelClearing r) ClearingCancelled (pure . responseCancelledClearing) none
    CorrectClearingOp r ->
        Write
            (with correctClearing r)
            ClearingCorrected
            (\x -> [responseCorrectedClearing x, responseCorrectingClearing x])
            none
    StartReconciliationOp r ->
        Write (with startReconciliation r) ReconciliationStarted (pure . responseReconciliation) none
    PairItemsOp r -> Write (with pairItems r) Paired (pure . responsePairedReconciliation) none
    UnpairItemsOp r -> Write (with unpairItems r) Unpaired (pure . responseUnpairedReconciliation) none
    JustifyDifferenceOp r -> Write (with justifyDifference r) Justified (pure . responseJustifiedReconciliation) none
    ConfirmReconciliationOp r ->
        Write
            (with confirmReconciliation r)
            ReconciliationConfirmed
            (pure . responseConfirmedReconciliation)
            none
