-- | 定期取引と期首の取崩しの操作と、実行するユースケース・応答から示す識別子（設計書 11.2）。
module Interface.Controller.Book.Operate.Recurring (recurringWrite) where

import Data.Text qualified as T

import Application.Command.Management.ChangeRecurringAmount (changeRecurringAmount)
import Application.Command.Management.DraftDueOccurrences (draftDueOccurrences)
import Application.Command.Management.DraftDueReversals (draftDueReversals)
import Application.Command.Management.DraftOccurrence (draftOccurrence)
import Application.Command.Management.DraftReversal (draftReversal)
import Application.Command.Management.RegisterRecurring (registerRecurring)
import Application.Command.Management.StopRecurring (stopRecurring)
import Application.Command.Management.WithdrawReversal (withdrawReversal)
import Application.Port.Management.ChangeRecurringAmount (responseRepriced)
import Application.Port.Management.DraftDueOccurrences (responseDueEntries, responseWithoutAmount)
import Application.Port.Management.DraftDueReversals
    ( responsePeriodNotOpen
    , responseReversalEntries
    )
import Application.Port.Management.DraftOccurrence (responseOccurrenceEntry)
import Application.Port.Management.DraftReversal (responseReversalEntry)
import Application.Port.Management.RegisterRecurring (responseRecurring)
import Application.Port.Management.StopRecurring (responseStopped)
import Application.Port.Management.WithdrawReversal (responseWithdrawnFrom)
import Interface.Catalog.Cli.Operation (Done (..))
import Interface.Catalog.Language (Language)
import Interface.Catalog.Management.Recurring (showWithoutAmount)
import Interface.Catalog.Management.Reversal (sayPeriodNotOpen)
import Interface.Cli.Operation.Type.Recurring
import Interface.Controller.Book.Operate.Write


recurringWrite :: Language -> RecurringOperation -> Write
recurringWrite lang = \case
    RegisterRecurringOp r ->
        Write (with registerRecurring r) RecurringAdded (pure . responseRecurring) none
    ChangeRecurringAmountOp r ->
        Write (with changeRecurringAmount r) RecurringRepriced (pure . responseRepriced) none
    StopRecurringOp r -> Write (with stopRecurring r) RecurringEnded (pure . responseStopped) none
    DraftOccurrenceOp r ->
        Write (with draftOccurrence r) OccurrenceDrafted (pure . responseOccurrenceEntry) none
    DraftDueOccurrencesOp r ->
        Write
            (with draftDueOccurrences r)
            OccurrenceDrafted
            responseDueEntries
            (\_ x -> [showWithoutAmount lang (T.show day) i | (i, day) <- responseWithoutAmount x])
    DraftReversalOp r ->
        Write (with draftReversal r) OccurrenceDrafted (pure . responseReversalEntry) none
    DraftDueReversalsOp ->
        Write
            draftDueReversals
            OccurrenceDrafted
            responseReversalEntries
            (\_ x -> [sayPeriodNotOpen lang (T.show day) i | (i, day) <- responsePeriodNotOpen x])
    WithdrawReversalOp r ->
        Write (with withdrawReversal r) PlanWithdrawn (pure . responseWithdrawnFrom) none
