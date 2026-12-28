-- | 管理会計とマスタの、型と欄の扱い。
module Query.Export.Classification.Management
    ( managementFields
    )
where

import Query.Export.Classification.Field


managementFields :: [TypeFields]
managementFields =
    [ shown
        "Domain.Management.AllocationRule.AllocationPresentation"
        [ "ReclassifyAllocation"
        , "SameLineAllocation"
        ]
    , shown
        "Domain.Management.AllocationRule.AllocationRule"
        [ "allocationId"
        , "ruleEarliest"
        , "ruleLater"
        ]
    , shown
        "Domain.Management.AllocationRule.AllocationVersion"
        [ "avBasis"
        , "avEffectiveFrom"
        , "avName"
        , "avPresentation"
        , "avSourceAccount"
        , "avSourceTags"
        , "avTargets"
        ]
    , shown
        "Domain.Management.AllocationRule.BasisKind"
        [ "AreaBasis"
        , "CustomBasis"
        , "HeadcountBasis"
        , "SalesBasis"
        , "WorkHoursBasis"
        ]
    , shown "Domain.Management.Budget.Budget" ["budgetEditions", "budgetFiscalYear", "budgetId"]
    , shown "Domain.Management.Budget.BudgetCellKey" ["bcAccount", "bcPeriod", "bcTags"]
    , shown "Domain.Management.Budget.BudgetEdition" ["beCells", "beLabel", "beReason"]
    , shown "Domain.Management.Schedule.DayOfMonth" ["EndOfMonth", "MonthDay"]
    , shown
        "Domain.Management.Department.Department"
        [ "departmentClosedOn"
        , "departmentContent"
        , "departmentId"
        ]
    , shown
        "Domain.Management.Department.DepartmentInput"
        [ "departmentCode"
        , "departmentName"
        , "departmentOpenedOn"
        ]
    , shown
        "Domain.Management.Dimension.Dimension"
        [ "dimensionId"
        , "dimensionName"
        , "dimensionStatus"
        , "dimensionValues"
        ]
    , shown "Domain.Management.Dimension.DimensionStatus" ["DimensionActive", "DimensionInactive"]
    , shown
        "Domain.Management.Dimension.DimensionValue"
        [ "validFrom"
        , "validTo"
        , "valueCode"
        , "valueId"
        , "valueName"
        ]
    , shown
        "Domain.Management.Hierarchy.HierarchyVersion"
        [ "hierarchyEffectiveFrom"
        , "hierarchyParents"
        , "hierarchyReason"
        ]
    , shown
        "Domain.Management.State.ManagementState"
        [ "allocations"
        , "budgets"
        , "departments"
        , "dimensions"
        , "hierarchy"
        , "reassignments"
        , "recurring"
        , "withdrawn"
        ]
    , shown
        "Domain.Management.Recurring.RecurringInput"
        [ "riAmounts"
        , "riContract"
        , "riDescription"
        , "riEndsOn"
        , "riSchedule"
        , "riStartsOn"
        , "riTemplate"
        ]
    , shown "Domain.Management.Recurring.RecurringStatus" ["RecurringActive", "RecurringInactive"]
    , shown
        "Domain.Management.Recurring.RecurringTransaction"
        [ "recurringContent"
        , "recurringId"
        , "recurringStatus"
        ]
    , shown "Domain.Management.Schedule.Schedule" ["Monthly", "Yearly"]
    , shown
        "Domain.Management.Event.TagReassignment"
        [ "tagAfter"
        , "tagBefore"
        , "tagEntry"
        , "tagLine"
        , "tagReason"
        ]
    , shown "Domain.Management.LineTax.AppliedRate" ["appliedRate", "rateBasis"]
    , shown "Domain.Management.LineTax.RateBasis" ["RateByRule", "RateStated"]
    , shown
        "Domain.Management.LineTax.PartyRegistration"
        [ "RegistrationAbsent"
        , "RegistrationConfirmed"
        , "RegistrationUnconfirmed"
        , "RegistrationWritten"
        ]
    , shown "Domain.Management.Tags.LineTags" ["tagCustom", "tagDepartment", "tagOffice", "tagTax"]
    , shown
        "Domain.Management.LineTax.LineTax"
        [ "lineTaxAmount"
        , "lineTaxInclusive"
        , "lineTaxRate"
        , "lineTaxRegistration"
        , "lineTaxTreatment"
        ]
    , shown "Domain.Management.Tags.PeriodKey" ["PeriodKey"]
    , shown
        "Domain.Management.LineTax.TaxTreatment"
        [ "ExportExempt"
        , "NonTaxable"
        , "NotSubjectToTax"
        , "ReducedFood"
        , "ReducedNewspaper"
        , "StandardRated"
        , "TreatmentUnconfirmed"
        ]
    , shown "Domain.Master.Counterparty.InvoiceRegistrationNumber" ["InvoiceRegistrationNumber"]
    , shown
        "Domain.Master.JournalTemplate.State.JournalTemplate"
        [ "journalTemplateContent"
        , "journalTemplateId"
        , "journalTemplateStatus"
        ]
    , shown
        "Domain.Master.JournalTemplate.State.JournalTemplateInput"
        [ "jtDescription"
        , "jtLines"
        , "jtName"
        , "jtSearchTerms"
        ]
    , shown "Domain.Master.JournalTemplate.State.JournalTemplateState" ["JournalTemplateState"]
    , shown "Domain.Master.JournalTemplate.State.JournalTemplateStatus" ["Active", "Inactive"]
    , shown
        "Domain.Master.JournalTemplate.State.TemplateLine"
        [ "tlAccount"
        , "tlAmount"
        , "tlCounterparty"
        , "tlSide"
        , "tlSubaccount"
        ]
    , shown "Domain.ProductionProject.ProductionCost" ["costAmount", "costNote", "costOn"]
    , shown
        "Domain.ProductionProject.ProductionProject"
        [ "productionCostsOf"
        , "productionProjectIdOf"
        , "productionProjectInputOf"
        , "projectStateOf"
        ]
    , shown "Domain.ProductionProject.ProductionProjectInput" ["projectStartedOn", "projectTitle"]
    , shown "Domain.ProductionProject.ProductionProjectState" ["ProductionProjectState"]
    , shown
        "Domain.ProductionProject.ProjectStateKind"
        [ "Abandoned"
        , "Completed"
        , "Producing"
        , "Released"
        ]
    , shown "Domain.Royalty.EstimateMethod" ["ExpectedValue", "MostLikelyAmount"]
    , shown "Domain.Royalty.RoyaltyEstimate" ["royaltyEstimateIdOf", "royaltyEstimateInputOf"]
    , shown
        "Domain.Royalty.RoyaltyEstimateInput"
        [ "estimateAmount"
        , "estimateBasis"
        , "estimateConstrainedAmount"
        , "estimateConstraintReason"
        , "estimateContract"
        , "estimateMethod"
        , "estimatePeriodEnd"
        , "estimatePeriodStart"
        , "estimateRecordedOn"
        ]
    , shown "Domain.Royalty.RoyaltyPeriod" ["royaltyContract", "royaltyFrom", "royaltyTo"]
    , shown "Domain.Royalty.RoyaltyReport" ["royaltyReportIdOf", "royaltyReportInputOf"]
    , shown
        "Domain.Royalty.RoyaltyReportInput"
        [ "reportAmount"
        , "reportContract"
        , "reportNote"
        , "reportPeriodEnd"
        , "reportPeriodStart"
        , "reportReportedOn"
        ]
    , shown "Domain.Royalty.RoyaltyState" ["royaltyEstimates", "royaltyReports"]
    ]
