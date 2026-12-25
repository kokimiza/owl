-- | 税務判定と登録の確認の出力
module Query.Export.Tax
    ( taxValue
    , taxAssessmentValue
    , taxCategoryCode
    , taxBasisValue
    , deductionValue
    , registrationStandingCode
    , taxStatusValue
    , registrationCheckValue
    , registrationStatusValue
    )
where

import Data.List (sortOn)
import Data.Text (Text)

import Data.Text qualified as T

import Domain.Book (BookState, bookTax)
import Domain.LegalRule (Condition (..), ruleSetVersionText)
import Domain.Shared.Reason (reasonToText)
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessment
    , TaxAssessmentInput (..)
    , TaxAssessmentStatus (..)
    , TaxBasis (..)
    , TaxCategory (..)
    , allRegistrationChecks
    , allTaxAssessments
    , needsReview
    , taxAssessmentBasis
    , taxAssessmentCalculation
    , taxAssessmentDeduction
    , taxAssessmentDeductionRules
    , taxAssessmentEvaluatedAt
    , taxAssessmentId
    , taxAssessmentInput
    , taxAssessmentOpenConditions
    , taxAssessmentRegistration
    , taxAssessmentRules
    , taxAssessmentStatus
    )
import Domain.Tax.Registration
    ( RegistrationCheck (..)
    , RegistrationStanding (..)
    , RegistrationStatus (..)
    )
import Domain.Taxpayer (taxPeriodText)
import Query.Export.Decision
import Query.Export.Document
import Query.Export.LegalRule
import Query.Export.Node
import Query.Export.Value
import Query.Traceability (NodeRef (..))


taxValue :: BookState -> ExportValue
taxValue state =
    ValueObject
        [ ("assessments", ValueList (map taxAssessmentValue assessments))
        , ("registration_checks", ValueList (map registrationCheckValue checks))
        ]
    where
        assessments = sortOn taxAssessmentId (allTaxAssessments (bookTax state))
        checks = allRegistrationChecks (bookTax state)


taxAssessmentValue :: TaxAssessment -> ExportValue
taxAssessmentValue assessment =
    ValueObject
        [ ("id", text (idText (taxAssessmentId assessment)))
        , ("subject", text (nodeRefId (EntityNode (taxSubject input))))
        , ("tax_period", text (taxPeriodText (taxPeriod input)))
        , ("category", text (taxCategoryCode (taxCategory input)))
        , ("rate", maybeText (rationalText <$> taxRate input))
        , ("taxable_amount_minor", maybeText (moneyMinor <$> taxableAmount input))
        , ("tax_amount_minor", maybeText (moneyMinor <$> taxAmount input))
        , ("currency", text "JPY")
        , ("evidence_ids", ValueList (map (text . idText) (taxEvidence input)))
        , ("counterparty_id", maybeText (idText <$> taxCounterparty input))
        , ("transaction_day", maybeDay (taxTransactionDay input))
        , ("basis", taxBasisValue (taxAssessmentBasis assessment))
        , ("open_conditions", ValueList [text c | Condition c <- taxAssessmentOpenConditions assessment])
        , ("deduction", deductionValue (taxAssessmentDeduction assessment))
        ,
            ( "deduction_rules"
            , ValueList (map legalRuleRefValue (taxAssessmentDeductionRules assessment))
            )
        ,
            ( "registration_standing"
            , maybeText (registrationStandingCode <$> taxAssessmentRegistration assessment)
            )
        , ("rule_set_version", text (ruleSetVersionText (taxAssessmentRules assessment)))
        , ("evaluated_at", text (T.show (taxAssessmentEvaluatedAt assessment)))
        , ("status", taxStatusValue (taxAssessmentStatus assessment))
        , ("needs_review", ValueBool (needsReview assessment))
        , ("rounding", maybe ValueNull roundingValue (taxAssessmentCalculation assessment))
        ]
    where
        input = taxAssessmentInput assessment


taxCategoryCode :: TaxCategory -> Text
taxCategoryCode = \case
    Taxable -> "taxable"
    NonTaxable -> "non-taxable"
    NotSubjectToTax -> "not-subject-to-tax"
    ExportExempt -> "export-exempt"


taxBasisValue :: TaxBasis -> ExportValue
taxBasisValue = \case
    RuleBasis ref -> statusObject "rule" [("rule", legalRuleRefValue ref)]
    NoRuleBasis gap -> statusObject "no-rule-needs-review" [("gap", text (T.pack (show gap)))]


deductionValue :: DeductionEligibility -> ExportValue
deductionValue = \case
    DeductionNotEvaluated -> statusObject "not-evaluated" []
    DeductionEligible amount ->
        statusObject "eligible" [("amount_minor", text (moneyMinor amount))]
    DeductionPartial ratio amount ->
        statusObject
            "partial-transitional"
            [ ("ratio", text (rationalText ratio))
            , ("amount_minor", text (moneyMinor amount))
            ]
    DeductionNotEligible -> statusObject "not-eligible" []
    DeductionNeedsReview reasons ->
        statusObject "needs-review" [("reasons", ValueList (map text reasons))]
    DeductionNotApplicable -> statusObject "not-applicable" []


registrationStandingCode :: RegistrationStanding -> Text
registrationStandingCode = \case
    StandingUnknown -> "unknown"
    StandingRegistered -> "registered"
    StandingNotRegistered -> "not-registered"


taxStatusValue :: TaxAssessmentStatus -> ExportValue
taxStatusValue = \case
    CurrentAssessment -> statusObject "current" []
    Superseded by reason ->
        statusObject
            "superseded"
            [("superseded_by", text (idText by)), ("reason", text (reasonToText reason))]


registrationCheckValue :: RegistrationCheck -> ExportValue
registrationCheckValue check =
    ValueObject
        [ ("id", text (idText (checkId check)))
        , ("counterparty_id", text (idText (checkCounterparty check)))
        , ("registration_number", text (checkNumber check))
        , ("format_valid", ValueBool (checkFormatValid check))
        , ("status", registrationStatusValue (checkStatus check))
        , ("checked_at", text (T.show (checkCheckedAt check)))
        , ("source", text (checkSource check))
        ]


registrationStatusValue :: RegistrationStatus -> ExportValue
registrationStatusValue = \case
    RegistrationUnknown -> statusObject "unknown" []
    RegistrationActive from untilDay ->
        statusObject
            "active"
            [("from", text (dayText from)), ("until", maybeDay untilDay)]
    RegistrationInactive -> statusObject "inactive" []
