-- | 事実・判断・方針・評価の、型と欄の扱い。
module Query.Export.Classification.Judgement
    ( judgementFields
    )
where

import Query.Export.Classification.Field


judgementFields :: [TypeFields]
judgementFields =
    [ shown "Domain.Assessment.AffectedPeriod" ["affectedPeriod", "closedBy", "reportedIn"]
    , shown "Domain.Assessment.Answer" ["No", "Undetermined", "Yes"]
    , shown "Domain.Assessment.Assessment" ["Assessment"]
    , shown "Domain.Assessment.AssessmentContent" ["ErrorContent", "MaterialityContent"]
    , shown "Domain.Assessment.AssessmentState" ["AssessmentState"]
    , shown "Domain.Assessment.AssessmentStatus" ["Confirmed", "Proposed", "Superseded", "Withdrawn"]
    , shown
        "Domain.Assessment.ErrorConclusion"
        [ "CurrentPeriodError"
        , "NotAnError"
        , "PriorPeriodError"
        ]
    , shown
        "Domain.Assessment.FactorKind"
        [ "AffectsUsersDecisions"
        , "ChangesTrend"
        , "EarningsManagement"
        , "Fraud"
        , "LegalViolation"
        , "OtherFactor"
        , "RelatedParty"
        , "TurnsProfitIntoLoss"
        ]
    , shown "Domain.Assessment.Materiality" ["Material", "NotMaterial"]
    , shown "Domain.Assessment.Measure" ["Measure"]
    , shown "Domain.Assessment.QualitativeFactor" ["QualitativeFactor"]
    , shown "Domain.Assessment.ReportStage" ["Approved", "Finalized", "Issued"]
    , shown
        "Domain.Decision.Record.AccountingDecision"
        [ "appliedPolicy"
        , "decisionKey"
        , "factRevisions"
        , "recordedInput"
        , "recordedStatus"
        ]
    , shown "Domain.Decision.Record.Amends" ["AmendsByAdjustment", "AmendsByCorrection"]
    , shown
        "Domain.Decision.Record.Calculation"
        [ "calculationInputs"
        , "calculationMethod"
        , "calculationResult"
        , "calculationRounding"
        , "calculationSteps"
        ]
    , shown
        "Domain.Decision.Record.DecisionInput"
        [ "inputActor"
        , "inputBasisFacts"
        , "inputCalculation"
        , "inputChange"
        , "inputDecidedOn"
        , "inputEffectiveOn"
        , "inputEstimates"
        , "inputImpracticable"
        , "inputKind"
        , "inputManual"
        , "inputOutcome"
        , "inputPeriodEffects"
        , "inputReason"
        , "inputSubjects"
        , "inputTreatment"
        ]
    , shown
        "Domain.Decision.Record.DecisionKind"
        [ "Classification"
        , "Estimate"
        , "Measurement"
        , "NonRecognition"
        , "Recognition"
        , "Settlement"
        ]
    , shown "Domain.Decision.State.DecisionState" ["DecisionState"]
    , shown
        "Domain.Decision.Record.DecisionStatus"
        [ "Confirmed"
        , "Proposed"
        , "Superseded"
        , "Withdrawn"
        ]
    , shown
        "Domain.Decision.Record.EstimateBasis"
        [ "estimateAssumptions"
        , "estimateEffectiveOn"
        , "estimateName"
        , "estimateUnit"
        , "estimateValue"
        ]
    , shown "Domain.Decision.Record.Outcome" ["NoPosting", "Postings"]
    , shown
        "Domain.Decision.Record.PeriodEffect"
        [ "effectAccount"
        , "effectAmount"
        , "effectCalculation"
        , "effectYear"
        ]
    , shown
        "Domain.Fact.Entity.BusinessEvent"
        ["factKey", "recordedOrigin", "recordedStatus", "revisions"]
    , shown
        "Domain.Fact.Content.FactContent"
        [ "amount"
        , "contract"
        , "counterparty"
        , "dates"
        , "description"
        , "items"
        , "kind"
        ]
    , shown
        "Domain.Fact.Content.FactDates"
        [ "availableOn"
        , "contractedOn"
        , "invoicedOn"
        , "occurredOn"
        , "settledOn"
        ]
    , shown
        "Domain.Fact.Content.FactKind"
        [ "Borrowing"
        , "CapitalContribution"
        , "OtherFact"
        , "OwnerContribution"
        , "OwnerDrawing"
        , "Payment"
        , "Purchase"
        , "Receipt"
        , "Refund"
        , "Repayment"
        , "ResourceAcquisition"
        , "ResourceDisposal"
        , "Return"
        , "Sale"
        , "Transfer"
        ]
    , shown "Domain.Fact.Link.FactLink" ["FactLink"]
    , shown "Domain.Fact.Link.FactLinkStatus" ["FactLinkActive", "FactLinkRevokedStatus"]
    , shown "Domain.Fact.Content.FactOrigin" ["Manual", "Observed"]
    , shown "Domain.Fact.Link.FactRelationKind" ["Modifies", "Refunds", "RelatedTo", "Returns", "Settles"]
    , shown "Domain.Fact.State.FactState" ["discardedFacts", "factLinks", "facts"]
    , shown "Domain.Fact.Entity.FactStatus" ["Confirmed", "Draft", "Retracted"]
    , shown "Domain.Fact.Content.KnownOn" ["Declared", "DefaultedToRecordedDay"]
    , shown "Domain.Fact.Content.Revision" ["Revision"]
    , shown "Domain.Fact.Content.RevisionKind" ["AddsInformation", "CorrectsRecord"]
    , shown
        "Domain.Policy.Rule.DecisionRule"
        [ "drAutoConfirm"
        , "drId"
        , "drPropose"
        , "drVersion"
        , "drWhen"
        ]
    , shown "Domain.Policy.Content.DepreciationDefaults" ["DepreciationDefaults"]
    , shown "Domain.Policy.Content.DepreciationMethod" ["StraightLine"]
    , shown "Domain.Policy.Content.DepreciationStart" ["FromAvailableMonth"]
    , shown
        "Domain.Policy.Content.EvidenceRule"
        [ "requiresManualFactEvidence"
        , "requiresManualJournalEvidence"
        , "requiresOpeningEvidence"
        ]
    , shown "Domain.Policy.Content.MeasurementBasis" ["HistoricalCost"]
    , shown
        "Domain.Policy.Content.PolicyContent"
        [ "capitalizationThreshold"
        , "depreciationDefaults"
        , "evidenceRule"
        , "measurementBasis"
        , "policyRounding"
        , "policyRules"
        , "policyTransition"
        , "standardReferences"
        , "supportedTreatments"
        ]
    , shown "Domain.Policy.State.PolicyState" ["PolicyState"]
    , shown "Domain.Policy.Content.PolicyTransition" ["Prospective", "Retrospective"]
    , shown "Domain.Policy.State.PolicyVersion" ["PolicyVersion"]
    , shown
        "Domain.Policy.Rule.RuleCondition"
        [ "rcCounterparty"
        , "rcDescriptionContains"
        , "rcFactKind"
        , "rcMaxAmount"
        , "rcMinAmount"
        , "rcSourceAccount"
        ]
    , shown "Domain.Policy.Rule.RuleLineTemplate" ["rltAccount", "rltShare", "rltSide", "rltSubaccount"]
    , shown "Domain.Policy.Rule.RuleOutcome" ["roLines", "roTreatment"]
    , shown "Domain.Policy.Content.StandardRef" ["ConceptualFramework", "IAS1", "IAS16", "IAS8", "IFRS15"]
    , shown
        "Domain.Policy.Rule.Treatment"
        [ "Borrow"
        , "CapitalizePPE"
        , "Depreciate"
        , "Dispose"
        , "Expense"
        , "NoEntry"
        , "OtherTreatment"
        , "OwnerEquity"
        , "RecognizePayable"
        , "RecognizeReceivable"
        , "RecognizeRevenue"
        , "Repay"
        , "SettleOpenItem"
        , "TransferFunds"
        ]
    ]
