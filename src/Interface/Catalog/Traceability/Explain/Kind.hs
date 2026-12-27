{-# LANGUAGE TemplateHaskell #-}

-- | 文言：記録の種類と状態（正本は @messages/traceability/explain/kind/@）。
module Interface.Catalog.Traceability.Explain.Kind
    ( kindEvidenceText
    , kindObservationText
    , kindFactText
    , kindPolicyText
    , kindAssessmentText
    , kindDecisionText
    , kindJournalText
    , kindLineText
    , kindClearingText
    , kindReconciliationText
    , kindResourceText
    , kindImportText
    , kindAccountText
    , kindCloseText
    , kindReportText
    , kindFigureText
    , kindOfficeText
    , kindCounterpartyText
    , kindContractText
    , kindTemplateText
    , kindSubaccountText
    , statusActiveText
    , statusDraftText
    , statusPostedText
    , statusCancelledText
    , statusSupersededText
    , statusWithdrawnText
    , statusRetractedText
    , statusReopenedText
    , statusInactiveText
    , statusMissingText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/kind"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


kindEvidenceText :: Language -> Text
kindEvidenceText lang = kindEvidence (localeOf lang)


kindObservationText :: Language -> Text
kindObservationText lang = kindObservation (localeOf lang)


kindFactText :: Language -> Text
kindFactText lang = kindFact (localeOf lang)


kindPolicyText :: Language -> Text
kindPolicyText lang = kindPolicy (localeOf lang)


kindAssessmentText :: Language -> Text
kindAssessmentText lang = kindAssessment (localeOf lang)


kindDecisionText :: Language -> Text
kindDecisionText lang = kindDecision (localeOf lang)


kindJournalText :: Language -> Text
kindJournalText lang = kindJournal (localeOf lang)


kindLineText :: Language -> Text
kindLineText lang = kindLine (localeOf lang)


kindClearingText :: Language -> Text
kindClearingText lang = kindClearing (localeOf lang)


kindReconciliationText :: Language -> Text
kindReconciliationText lang = kindReconciliation (localeOf lang)


kindResourceText :: Language -> Text
kindResourceText lang = kindResource (localeOf lang)


kindImportText :: Language -> Text
kindImportText lang = kindImport (localeOf lang)


kindAccountText :: Language -> Text
kindAccountText lang = kindAccount (localeOf lang)


kindCloseText :: Language -> Text
kindCloseText lang = kindClose (localeOf lang)


kindReportText :: Language -> Text
kindReportText lang = kindReport (localeOf lang)


kindFigureText :: Language -> Text
kindFigureText lang = kindFigure (localeOf lang)


kindOfficeText :: Language -> Text
kindOfficeText lang = kindOffice (localeOf lang)


kindCounterpartyText :: Language -> Text
kindCounterpartyText lang = kindCounterparty (localeOf lang)


kindContractText :: Language -> Text
kindContractText lang = kindContract (localeOf lang)


kindTemplateText :: Language -> Text
kindTemplateText lang = kindTemplate (localeOf lang)


kindSubaccountText :: Language -> Text
kindSubaccountText lang = kindSubaccount (localeOf lang)


statusActiveText :: Language -> Text
statusActiveText lang = statusActive (localeOf lang)


statusDraftText :: Language -> Text
statusDraftText lang = statusDraft (localeOf lang)


statusPostedText :: Language -> Text
statusPostedText lang = statusPosted (localeOf lang)


statusCancelledText :: Language -> Text
statusCancelledText lang = statusCancelled (localeOf lang)


statusSupersededText :: Language -> Text
statusSupersededText lang = statusSuperseded (localeOf lang)


statusWithdrawnText :: Language -> Text
statusWithdrawnText lang = statusWithdrawn (localeOf lang)


statusRetractedText :: Language -> Text
statusRetractedText lang = statusRetracted (localeOf lang)


statusReopenedText :: Language -> Text
statusReopenedText lang = statusReopened (localeOf lang)


statusInactiveText :: Language -> Text
statusInactiveText lang = statusInactive (localeOf lang)


statusMissingText :: Language -> Text
statusMissingText lang = statusMissing (localeOf lang)
