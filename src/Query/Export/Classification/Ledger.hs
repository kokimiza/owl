-- | 帳簿・仕訳・消込・照合・締め・固定資産の、型と欄の扱い。
module Query.Export.Classification.Ledger
    ( ledgerFields
    )
where

import Query.Export.Classification.Field


ledgerFields :: [TypeFields]
ledgerFields =
    [ shown "Domain.Asset.Resource.AssetAccounts" ["AssetAccounts"]
    , shown "Domain.Asset.State.AssetState" ["AssetState"]
    , shown
        "Domain.Asset.Resource.AssetValuation"
        [ "acquisitionCost"
        , "assetAccounts"
        , "capitalization"
        , "disposal"
        , "estimates"
        , "valuedResource"
        ]
    , shown "Domain.Asset.Resource.Disposal" ["Disposal"]
    , shown "Domain.Asset.Resource.EconomicResource" ["EconomicResource"]
    , shown "Domain.Asset.Resource.EstimateInput" ["EstimateInput"]
    , shown
        "Domain.Asset.Resource.EstimateVersion"
        [ "carryingBase"
        , "effectiveFrom"
        , "estimateKey"
        , "estimateTerms"
        , "policyRef"
        , "roundingMethod"
        ]
    , shown
        "Domain.Asset.Resource.ResourceInput"
        [ "acquiredOn"
        , "acquisitionFacts"
        , "availableOn"
        , "resourceName"
        , "serialNumber"
        ]
    , shown "Domain.Book.Account.Entity.Side" ["Credit", "Debit"]
    , shown
        "Domain.Book.Transaction.TxHeader"
        [ "txActor"
        , "txBook"
        , "txId"
        , "txLink"
        , "txRecordedAt"
        ]
    , shown "Domain.Book.Transaction.TxLink" ["Follows", "Genesis", "Merges", "Resolves"]
    , shown "Domain.Clearing.Clearing.Allocation" ["Allocation"]
    , shown
        "Domain.Clearing.Clearing.Clearing"
        [ "allocations"
        , "appliedOn"
        , "clearingAccount"
        , "clearingId"
        , "clearingStatus"
        , "memo"
        , "replaces"
        ]
    , shown "Domain.Clearing.Clearing.ClearingState" ["ClearingState"]
    , shown "Domain.Clearing.Clearing.ClearingStatus" ["Active", "Cancelled"]
    , shown "Domain.Closing.Entity.Ack" ["Ack"]
    , shown "Domain.Closing.Entity.CloseStatus" ["Active", "Reopened"]
    , shown "Domain.Closing.Entity.CloseTarget" ["AnnualPeriod", "MonthlyPeriod"]
    , shown "Domain.Closing.State.ClosingState" ["ClosingState"]
    , shown
        "Domain.Closing.Entity.PeriodClose"
        [ "closeKey"
        , "completedChecks"
        , "coveredDates"
        , "finalizedReports"
        , "governingPolicies"
        , "recordedAcks"
        , "recordedStatus"
        , "sequenceNumber"
        , "targetScope"
        ]
    , shown "Domain.EntityLifecycle.Closure" ["closureIdOf", "closureInputOf"]
    , shown
        "Domain.EntityLifecycle.ClosureInput"
        [ "closureEffectiveOn"
        , "closureKind"
        , "closureReason"
        ]
    , shown
        "Domain.EntityLifecycle.ClosureKind"
        [ "BusinessClosure"
        , "Dissolution"
        , "LiquidationCompleted"
        ]
    , shown
        "Domain.EntityLifecycle.FiscalYearChange"
        [ "fiscalYearChangeIdOf"
        , "fiscalYearChangeInputOf"
        ]
    , shown
        "Domain.EntityLifecycle.FiscalYearChangeInput"
        [ "changeDecidedOn"
        , "changeFiscalYear"
        , "changeReason"
        ]
    , shown
        "Domain.EntityLifecycle.GoingConcernAssessment"
        [ "goingConcernAssessmentIdOf"
        , "goingConcernAssessmentInputOf"
        ]
    , shown
        "Domain.EntityLifecycle.GoingConcernAssessmentInput"
        [ "assessmentBasis"
        , "assessmentConclusion"
        , "assessmentEvaluator"
        , "assessmentManagementPlan"
        , "assessmentOn"
        , "assessmentPeriodLabel"
        ]
    , shown
        "Domain.EntityLifecycle.GoingConcernConclusion"
        [ "GoingConcernBasisNotAppropriate"
        , "MaterialUncertainty"
        , "NoMaterialUncertainty"
        ]
    , shown
        "Domain.EntityLifecycle.LifecycleState"
        [ "closuresOf"
        , "fiscalYearChangesOf"
        , "goingConcernAssessmentsOf"
        ]
    , shown
        "Domain.Ledger.JournalEntry.Line.LineInput"
        [ "liAccount"
        , "liAmount"
        , "liCounterparty"
        , "liDueDate"
        , "liMemo"
        , "liResource"
        , "liSide"
        , "liSubaccount"
        , "liTags"
        ]
    , shown "Domain.Period.FiscalYear.FiscalYear" ["fiscalYearId", "periods", "yearEnd", "yearStart"]
    , shown "Domain.Period.FiscalYear.FiscalYearId" ["FiscalYearId"]
    , shown "Domain.Period.FiscalYear.FiscalYearState" ["FiscalYearState"]
    , shown "Domain.Period.FiscalYear.Period" ["periodEnd", "periodId", "periodStart"]
    , shown "Domain.Period.FiscalYear.PeriodId" ["PeriodId"]
    , shown
        "Domain.Reconciliation.Pair.DifferenceKind"
        [ "ExternalError"
        , "OtherDifference"
        , "TimingDifference"
        ]
    , shown "Domain.Reconciliation.Pair.Justification" ["Justification"]
    , shown "Domain.Reconciliation.Record.ManualBalance" ["ManualBalance"]
    , shown "Domain.Reconciliation.Pair.Pair" ["Pair"]
    , shown "Domain.Reconciliation.Pair.PairBasis" ["ManuallyPaired", "ViaTrace"]
    , shown
        "Domain.Reconciliation.Record.RecResult"
        [ "coverageGaps"
        , "difference"
        , "ledgerBalance"
        , "statementBalance"
        , "unexplained"
        , "unmatchedLines"
        , "unmatchedObservations"
        ]
    , shown
        "Domain.Reconciliation.Record.Reconciliation"
        [ "recAccount"
        , "recCoverage"
        , "recId"
        , "recJustifications"
        , "recManualBalance"
        , "recPairs"
        , "recReplaces"
        , "recSide"
        , "recSources"
        , "recStatus"
        ]
    , shown "Domain.Reconciliation.State.ReconciliationState" ["ReconciliationState"]
    , shown
        "Domain.Reconciliation.Record.ReconciliationStatus"
        [ "ReconciliationConfirmedStatus"
        , "ReconciliationDraft"
        , "ReconciliationSupersededStatus"
        ]
    ]
