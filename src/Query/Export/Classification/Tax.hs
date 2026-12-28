-- | 税務と納税者の、型と欄の扱い。
module Query.Export.Classification.Tax
    ( taxFields
    )
where

import Query.Export.Classification.Field


taxFields :: [TypeFields]
taxFields =
    [ shown
        "Domain.Tax.Assessment.DeductionEligibility"
        [ "DeductionEligible"
        , "DeductionNeedsReview"
        , "DeductionNotApplicable"
        , "DeductionNotEligible"
        , "DeductionNotEvaluated"
        , "DeductionPartial"
        ]
    , shown
        "Domain.Tax.Registration.RegistrationCheck"
        [ "checkCheckedAt"
        , "checkCounterparty"
        , "checkFormatValid"
        , "checkId"
        , "checkNumber"
        , "checkSource"
        , "checkStatus"
        ]
    , shown
        "Domain.Tax.Registration.RegistrationStanding"
        [ "StandingNotRegistered"
        , "StandingRegistered"
        , "StandingUnknown"
        ]
    , shown
        "Domain.Tax.Registration.RegistrationStatus"
        [ "RegistrationActive"
        , "RegistrationInactive"
        , "RegistrationUnknown"
        ]
    , shown
        "Domain.Tax.Assessment.TaxAssessment"
        [ "storedBasis"
        , "storedCalculation"
        , "storedDeduction"
        , "storedDeductionRules"
        , "storedEvaluatedAt"
        , "storedId"
        , "storedInput"
        , "storedOpenConditions"
        , "storedRegistration"
        , "storedRules"
        , "storedStatus"
        ]
    , shown
        "Domain.Tax.Assessment.TaxAssessmentInput"
        [ "taxAmount"
        , "taxAmountIncludedTotal"
        , "taxAnswers"
        , "taxCategory"
        , "taxCounterparty"
        , "taxEvidence"
        , "taxPeriod"
        , "taxRate"
        , "taxRule"
        , "taxSubject"
        , "taxSupplierTotal"
        , "taxTransactionDay"
        , "taxableAmount"
        ]
    , shown "Domain.Tax.Assessment.TaxAssessmentStatus" ["CurrentAssessment", "Superseded"]
    , shown "Domain.Tax.Assessment.TaxBasis" ["NoRuleBasis", "RuleBasis"]
    , shown
        "Domain.Tax.Assessment.TaxCategory"
        [ "ExportExempt"
        , "NonTaxable"
        , "NotSubjectToTax"
        , "Taxable"
        ]
    , shown "Domain.Tax.State.TaxState" ["assessments", "bySubject", "registrationChecks"]
    , shown
        "Domain.TaxReturn.FilingDifference"
        [ "differenceBookAmount"
        , "differenceFiledAmount"
        , "differenceLabel"
        , "differenceNote"
        ]
    , shown "Domain.TaxReturn.FilingKind" ["AmendedReturn", "CorrectionByAuthority", "InitialReturn"]
    , shown "Domain.TaxReturn.TaxReturn" ["returnStatusOf", "taxReturnIdOf", "taxReturnInputOf"]
    , shown "Domain.TaxReturn.TaxReturnStatus" ["StandingReturn", "WithdrawnReturn"]
    , shown
        "Domain.TaxReturn.FiledTax"
        ["BusinessTax", "ConsumptionTax", "CorporateTax", "DepreciableAssetTax", "IncomeTax", "ResidentTax"]
    , shown
        "Domain.TaxReturn.TaxReturnInput"
        [ "returnAmends"
        , "returnDifferences"
        , "returnFiledOn"
        , "returnKind"
        , "returnPeriod"
        , "returnReason"
        , "returnReport"
        , "returnTax"
        ]
    , shown "Domain.TaxReturn.TaxReturnState" ["TaxReturnState"]
    , shown "Domain.Taxpayer.State.Jurisdiction" ["JP"]
    , shown
        "Domain.Taxpayer.Method.ConsumptionTaxMethod"
        [ "GeneralTaxation"
        , "SimplifiedTaxation"
        , "SpecialThreeTenths"
        , "SpecialTwoTenths"
        ]
    , shown
        "Domain.Taxpayer.Method.MethodEligibility"
        [ "Eligible"
        , "MethodNeedsReview"
        , "NotEligible"
        ]
    , shown
        "Domain.Taxpayer.Method.MethodSelection"
        [ "selectedMethod"
        , "selectionAnswers"
        , "selectionAppliedOn"
        , "selectionElection"
        ]
    , shown
        "Domain.Taxpayer.Method.TaxPeriodMethod"
        [ "methodEligibility"
        , "methodPeriod"
        , "methodRules"
        , "methodSelection"
        ]
    , shown
        "Domain.Taxpayer.Method.Unmet"
        [ "ConditionNotMet"
        , "ExceedsLimit"
        , "ExemptForPeriod"
        , "InvoiceNotRegistered"
        , "NotForTaxpayerType"
        , "OutsideApplicablePeriod"
        ]
    , shown
        "Domain.Taxpayer.Method.Unresolved"
        [ "BaseTaxableSalesUnknown"
        , "ConditionUnanswered"
        , "NotJudgedOutsideBusiness"
        , "RuleUnavailable"
        , "UnexpectedRuleValue"
        ]
    , shown "Domain.Taxpayer.Profile.Filing" ["BlueReturn", "NoBusinessFiling", "WhiteReturn"]
    , shown "Domain.Taxpayer.Profile.InvoiceRegistration" ["NotRegistered", "Registered"]
    , shown
        "Domain.Taxpayer.Profile.PeriodProfile"
        [ "profileBaseSales"
        , "profileBaseTaxableSales"
        , "profileConsumptionTax"
        , "profileFiling"
        , "profileFilingExtension"
        , "profileFiscalYear"
        , "profileInvoice"
        , "profilePeriod"
        , "profileRange"
        , "profileRules"
        , "profileTaxpayerType"
        ]
    , shown "Domain.Taxpayer.Profile.ProfileRecord" ["recordedCorrection", "recordedProfile"]
    , shown "Domain.Shared.TaxPeriod.TaxPeriodId" ["TaxPeriodId"]
    , shown
        "Domain.Taxpayer.State.Taxpayer"
        [ "storedContent"
        , "storedMethods"
        , "storedProfiles"
        , "storedTaxpayerId"
        ]
    , shown "Domain.Taxpayer.State.TaxpayerInput" ["businessName", "jurisdiction", "legalName"]
    , shown "Domain.Taxpayer.State.TaxpayerState" ["TaxpayerState"]
    ]
