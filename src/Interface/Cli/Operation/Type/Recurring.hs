-- | 定期取引と期首の取崩しの操作（設計書 11.2）。識別子はまだ解決していない文字列。
module Interface.Cli.Operation.Type.Recurring (RecurringOperation (..)) where

import Application.Port.Management.ChangeRecurringAmount (ChangeRecurringAmountRequest (..))
import Application.Port.Management.DraftDueOccurrences (DraftDueOccurrencesRequest (..))
import Application.Port.Management.DraftOccurrence (DraftOccurrenceRequest (..))
import Application.Port.Management.DraftReversal (DraftReversalRequest (..))
import Application.Port.Management.RegisterRecurring (RegisterRecurringRequest (..))
import Application.Port.Management.StopRecurring (StopRecurringRequest (..))
import Application.Port.Management.WithdrawReversal (WithdrawReversalRequest (..))


data RecurringOperation
    = RegisterRecurringOp RegisterRecurringRequest
    | ChangeRecurringAmountOp ChangeRecurringAmountRequest
    | StopRecurringOp StopRecurringRequest
    | DraftOccurrenceOp DraftOccurrenceRequest
    | DraftDueOccurrencesOp DraftDueOccurrencesRequest
    | DraftReversalOp DraftReversalRequest
    | DraftDueReversalsOp
    | WithdrawReversalOp WithdrawReversalRequest
    deriving stock (Eq, Show)
