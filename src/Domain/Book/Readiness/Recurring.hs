-- | 定期取引の点検。
module Domain.Book.Readiness.Recurring (stoppedRecurringCheck) where

import Data.Map.Strict qualified as Map

import Domain.Book.Readiness.Input
import Domain.Shared.Check
import Domain.Shared.DateRange
import Domain.Shared.Ref

import Domain.Ledger.Journal qualified as Journal
import Domain.Management qualified as Management


-- | 定期取引を止めた日以後の回から確定した仕訳（CHK-RCR-01、MG10）。
stoppedRecurringCheck :: DateRange -> ReadinessState -> CheckResult
stoppedRecurringCheck range state =
    checkRefs
        "CHK-RCR-01"
        Warning
        (not (null posted))
        [ RefJournal (Journal.entryId entry)
        | (occurrence, entry) <- posted
        , Management.isAfterStop (readinessManagement state) occurrence
        ]
    where
        posted =
            [ found
            | found@(_, entry) <- Map.toList (Management.occurrenceEntries (readinessLedger state))
            , Journal.entryStatus entry == Journal.Posted
            , containsDay range (Journal.accountingDate entry)
            ]
