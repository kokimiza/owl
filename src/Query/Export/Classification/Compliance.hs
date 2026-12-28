-- | 法令の規則・法定保存・期限の、型と欄の扱い。
module Query.Export.Classification.Compliance
    ( complianceFields
    )
where

import Query.Export.Classification.Field


complianceFields :: [TypeFields]
complianceFields =
    [ shown
        "Domain.Deadline.Completion.DeadlineCompletion"
        [ "completionKey"
        , "completionNote"
        , "completionOn"
        ]
    , shown "Domain.Deadline.Completion.DeadlineCompletionState" ["DeadlineCompletionState"]
    , shown "Domain.Deadline.Derivation.DeadlineKey" ["ContractDeadlineKey", "TaxDeadlineKey"]
    , shown
        "Domain.Deadline.Types.DeadlineCategory"
        [ "ContractNotice"
        , "ContractPayment"
        , "Notification"
        , "OtherDeadline"
        , "TaxFiling"
        , "TaxPayment"
        ]
    , shown
        "Domain.Deadline.Types.DueOffset"
        [ "DaysAfterPeriodEnd"
        , "FixedDayAfterPeriodEnd"
        , "MonthsAfterPeriodEnd"
        , "MonthsAfterPeriodStart"
        ]
    , shown
        "Domain.LegalRule.Applicability.Applicability"
        [ "forAcquisitions"
        , "forConsumptionTax"
        , "forDocuments"
        , "forTaxpayers"
        ]
    , shown "Domain.LegalRule.Rule.Condition" ["Condition"]
    , shown
        "Domain.LegalRule.Applicability.ConsumptionTaxStatus"
        ["ExemptBusiness", "NotInBusiness", "TaxableBusiness"]
    , shown
        "Domain.LegalRule.Rule.DeadlineValue"
        [ "deadlineValueCategory"
        , "deadlineValueDeferOnHoliday"
        , "deadlineValueOffset"
        , "deadlineValueUseExtension"
        ]
    , shown "Domain.LegalRule.Rule.EffectivePeriod" ["appliesFrom", "appliesUntil", "enactedOn"]
    , shown "Domain.LegalRule.Rule.EvaluatorVersion" ["EvaluatorVersion"]
    , shown
        "Domain.LegalRule.Rule.LegalRule"
        [ "appliesTo"
        , "effective"
        , "evaluator"
        , "exceptions"
        , "preconditions"
        , "review"
        , "ruleId"
        , "ruleName"
        , "ruleVersion"
        , "source"
        , "value"
        ]
    , shown "Domain.LegalRule.State.LegalRuleState" ["adoptedRules", "adoptedSets"]
    , shown "Domain.LegalRule.Rule.PeriodBasis" ["BusinessYear", "ConsumptionTaxPeriod"]
    , shown "Domain.LegalRule.Ref.LegalRuleRef" ["LegalRuleRef"]
    , shown "Domain.LegalRule.Ref.ReviewStatus" ["Draft", "PrimarySourceChecked"]
    , shown "Domain.LegalRule.Ref.RuleId" ["RuleId"]
    , shown "Domain.LegalRule.Ref.RuleVersion" ["RuleVersion"]
    , shown "Domain.LegalRule.Rule.RuleException" ["RuleException"]
    , shown "Domain.LegalRule.RuleSet.RuleGap" ["AmbiguousRules", "DraftOnly", "NoRuleFor"]
    , shown "Domain.LegalRule.RuleSet.RuleSet" ["storedRules", "storedSetVersion"]
    , shown "Domain.LegalRule.RuleSet.RuleSetVersion" ["RuleSetVersion"]
    , shown
        "Domain.LegalRule.Rule.RuleValue"
        [ "AllocationOrder"
        , "AmountCap"
        , "DeadlinePeriod"
        , "Flag"
        , "MinimumCount"
        , "Percentage"
        , "RetentionPeriod"
        , "Threshold"
        ]
    , shown
        "Domain.LegalRule.Rule.Source"
        [ "authority"
        , "provision"
        , "publishedOn"
        , "title"
        , "url"
        , "verifiedOn"
        ]
    , shown "Domain.LegalRule.Rule.StartRule" ["DayAfterInNextYear", "MonthsAfterPeriodEnd"]
    , shown
        "Domain.LegalRule.Applicability.TaxpayerType"
        ["Corporation", "IndividualBusiness", "NonBusinessIndividual"]
    , shown
        "Domain.Preservation.Classification.Classification"
        [ "classificationBasis"
        , "classifiedProfile"
        ]
    , shown
        "Domain.Preservation.Classification.ClassificationBasis"
        [ "ClassifiedByUser"
        , "DerivedFromAcquisition"
        ]
    , shown
        "Domain.Preservation.Classification.PreservationProfile"
        [ "ElectronicBookPreservation"
        , "ElectronicTransactionPreservation"
        , "NonStatutoryReference"
        , "PendingClassification"
        , "ScannerPreservation"
        , "TaxDocumentPreservation"
        ]
    , shown
        "Domain.Preservation.Compliance.Assessment.ComplianceAssessment"
        [ "complianceEvaluatedAt"
        , "complianceEvidence"
        , "complianceFindings"
        , "complianceId"
        , "complianceLocations"
        , "complianceResult"
        , "complianceRuleSet"
        , "complianceRules"
        , "complianceSupersedes"
        ]
    , shown
        "Domain.Preservation.Compliance.Finding.ComplianceResult"
        [ "Compliant"
        , "NeedsReview"
        , "NonCompliant"
        , "NotApplicable"
        , "NotEvaluated"
        , "NotJudged"
        , "PartiallyCompliant"
        ]
    , shown "Domain.Preservation.Compliance.Finding.Finding" ["Satisfied", "Undetermined", "Unsatisfied"]
    , shown
        "Domain.Preservation.Compliance.Finding.LocationFact"
        [ "factAvailability"
        , "factLocation"
        , "factObservedAt"
        , "factVerifiedAt"
        ]
    , shown
        "Domain.Preservation.Compliance.Finding.Problem"
        [ "BaseSalesExceed"
        , "BaseSalesUnknown"
        , "ColorScanRequired"
        , "ConditionDenied"
        , "ConditionUnanswered"
        , "DocumentClassUnknown"
        , "GradationTooLow"
        , "NoDeclaration"
        , "NoObligation"
        , "NoOriginalLocation"
        , "NoTamperMeasure"
        , "ObligationStillRunning"
        , "NotEvaluatedByOwl"
        , "OriginalNotVerified"
        , "OriginalState"
        , "OutsideBusinessRules"
        , "ResolutionTooLow"
        , "RetentionProblem"
        , "RuleProblem"
        , "ScanInfoMissing"
        , "ScanValueUnknown"
        , "SearchItemsUnconfirmed"
        , "TaxPeriodUnknown"
        , "Unclassified"
        , "UnexpectedRuleValue"
        , "UnrecognizedTamperMeasure"
        , "VerificationStale"
        ]
    , shown
        "Domain.Preservation.Compliance.Finding.Requirement"
        [ "ClassifiedRequirement"
        , "DeclaredCondition"
        , "ObligationRequirement"
        , "OriginalRequirement"
        , "ProfileRequirement"
        , "RetentionRequirement"
        , "RuleRequirement"
        , "ScannerClassRequirement"
        , "ScannerGradationRequirement"
        , "ScannerResolutionRequirement"
        , "SearchRequirement"
        , "TamperRequirement"
        ]
    , shown
        "Domain.Preservation.Measure.MeasureKind"
        [ "AccessTested"
        , "BackupVerified"
        , "CorrectionRecorded"
        , "DeletionPrevented"
        , "ExportedForInspection"
        , "IntegrityVerified"
        , "OriginalCaptured"
        , "OriginalStored"
        , "StorageRetentionConfigured"
        , "TamperPrevention"
        ]
    , shown
        "Domain.Preservation.Measure.PreservationRecord"
        [ "recordDetail"
        , "recordEvidence"
        , "recordId"
        , "recordLocation"
        , "recordMeasure"
        , "recordObligation"
        , "recordPerformedAt"
        , "recordPerformedBy"
        ]
    , shown
        "Domain.Preservation.Measure.TamperMeasure"
        [ "CorrectionHistorySystem"
        , "OtherMeasure"
        , "ProcessingRegulation"
        , "SpecifiedRecordSystem"
        , "TimestampApplied"
        , "TimestampReceived"
        ]
    , shown
        "Domain.Preservation.Obligation.ObligationInput"
        [ "obligationBaseDay"
        , "obligationCategory"
        , "obligationDeductionClaimed"
        , "obligationLossYear"
        ]
    , shown "Domain.Preservation.Obligation.ObligationStatus" ["ActiveObligation", "Released"]
    , shown
        "Domain.Preservation.Obligation.PreservationObligation"
        [ "storedEvidence"
        , "storedInput"
        , "storedObligationId"
        , "storedPeriod"
        , "storedRetention"
        , "storedStatus"
        ]
    , shown
        "Domain.Preservation.Obligation.RetentionRecord"
        [ "recordedInput"
        , "recordedReason"
        , "recordedResult"
        , "recordedRuleSet"
        ]
    , shown
        "Domain.Preservation.Practice.PracticeDeclaration"
        [ "declaredAnswers"
        , "declaredArrangement"
        ]
    , shown
        "Domain.Preservation.Practice.SearchArrangement"
        [ "GraceMeasure"
        , "OrganizedPaperOutput"
        , "OtherException"
        , "SalesThresholdExemption"
        , "SearchFunction"
        ]
    , shown
        "Domain.Preservation.State.PreservationState"
        [ "assessments"
        , "assessmentsByEvidence"
        , "classifications"
        , "declarations"
        , "obligations"
        , "obligationsByEvidence"
        , "records"
        , "recordsByEvidence"
        ]
    , shown
        "Domain.Preservation.Retention.DocumentCategory"
        [ "CashTransactionDocuments"
        , "FinancialStatements"
        , "OtherBooks"
        , "OtherDocuments"
        , "RelatedPartySpecifiedMatters"
        , "StatutoryBooks"
        ]
    , shown
        "Domain.Preservation.Retention.RetentionComponent"
        [ "componentBasis"
        , "componentStart"
        , "componentUntil"
        ]
    , shown
        "Domain.Preservation.Retention.RetentionGap"
        [ "BaseDayOutsidePeriod"
        , "BaseDayUnknown"
        , "DeductionUnknown"
        , "LossYearUnknown"
        , "NoBusinessRetention"
        , "RetentionRuleUnavailable"
        , "UnexpectedRetentionValue"
        ]
    , shown
        "Domain.Preservation.Retention.RetentionInput"
        [ "retentionBaseDay"
        , "retentionBusinessYear"
        , "retentionCategory"
        , "retentionConsumptionTaxPeriod"
        , "retentionDeductionClaimed"
        , "retentionFiling"
        , "retentionFilingExtension"
        , "retentionLossYear"
        , "retentionTaxpayer"
        ]
    , shown "Domain.Preservation.Retention.RetentionResult" ["retentionComponents", "retentionGaps"]
    ]
