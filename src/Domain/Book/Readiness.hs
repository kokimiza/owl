-- | 締めの対象期間に対する業務上の検証（設計書 7）。
module Domain.Book.Readiness
    ( CheckInputs (..)
    , emptyCheckInputs
    , ReadinessState (..)
    , evaluate
    )
where

import Domain.Book.Readiness.Balance
import Domain.Book.Readiness.Input
import Domain.Book.Readiness.Integrity
import Domain.Book.Readiness.Master
import Domain.Book.Readiness.Recurring
import Domain.Book.Readiness.Workflow
import Domain.Shared.Check
import Domain.Shared.DateRange

import Domain.Evidence qualified as Evidence


evaluate :: CheckInputs -> DateRange -> ReadinessState -> [CheckResult]
evaluate inputs range state =
    integrityChecks range state
        <> externalChecks inputs
        <> [notChecked "CHK-INT-04" | "CHK-INT-04" `notElem` map checkId (externalChecks inputs)]
        <> Evidence.checkEvidence
            (evidenceFiles inputs)
            (requiredEvidence range state)
            (readinessEvidence state)
        <> workflowChecks range state
        <> reconciliationChecks range state
        <> assetChecks range state
        <> changeChecks state
        <> reportChecks range state
        <> [preservationCheck (checkedAt inputs) state]
        <> [duplicateCheck range state]
        <> taxChecks state
        <> openItemChecks range state
        <> [ officeCheck state
           , masterReferenceCheck state
           , subaccountCodeCheck state
           , missingAssignmentCheck range state
           , closedAssignmentCheck range state
           , lookAlikeCheck state
           , lookAlikeContractCheck state
           , accruedInterestCheck range state
           , stoppedRecurringCheck range state
           ]
