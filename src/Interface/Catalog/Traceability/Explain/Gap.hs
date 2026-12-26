{-# LANGUAGE TemplateHaskell #-}

-- | 文言：根拠の不足（正本は @messages/traceability/explain/gap/@）。
module Interface.Catalog.Traceability.Explain.Gap
    ( gapNoDecisionText
    , gapNoFactText
    , gapNoPolicyText
    , gapNoCalculationText
    , gapEvidenceMissingText
    , gapEvidenceWaivedText
    , gapEvidenceFileMissingText
    , gapEvidenceFileAlteredText
    , gapEvidenceNotCheckedText
    , gapRecurrenceText
    , gapScheduleText
    , gapDanglingText
    , gapTxUnknownText
    , gapUnexplainedText
    , gapContributionsText
    , waiverNotRequiredText
    , waiverUnobtainableText
    , waiverNotYetObtainedText
    , waiverLostText
    , waiverLegalExceptionText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/gap"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


gapNoDecisionText :: Language -> Text
gapNoDecisionText lang = gapNoDecision (localeOf lang)


gapNoFactText :: Language -> Text
gapNoFactText lang = gapNoFact (localeOf lang)


gapNoPolicyText :: Language -> Text
gapNoPolicyText lang = gapNoPolicy (localeOf lang)


gapNoCalculationText :: Language -> Text
gapNoCalculationText lang = gapNoCalculation (localeOf lang)


gapEvidenceMissingText :: Language -> Text
gapEvidenceMissingText lang = gapEvidenceMissing (localeOf lang)


gapEvidenceWaivedText :: Language -> Text -> Text -> Text
gapEvidenceWaivedText lang kind reason = gapEvidenceWaived (localeOf lang) kind reason


gapEvidenceFileMissingText :: Language -> Text
gapEvidenceFileMissingText lang = gapEvidenceFileMissing (localeOf lang)


gapEvidenceFileAlteredText :: Language -> Text
gapEvidenceFileAlteredText lang = gapEvidenceFileAltered (localeOf lang)


gapEvidenceNotCheckedText :: Language -> Text
gapEvidenceNotCheckedText lang = gapEvidenceNotChecked (localeOf lang)


gapRecurrenceText :: Language -> Text -> Text -> Text
gapRecurrenceText = gapRecurrence . localeOf


gapScheduleText :: Language -> Text -> Text
gapScheduleText = gapSchedule . localeOf


gapDanglingText :: Language -> Text -> Text
gapDanglingText lang ref = gapDangling (localeOf lang) ref


gapTxUnknownText :: Language -> Text
gapTxUnknownText lang = gapTxUnknown (localeOf lang)


gapUnexplainedText :: Language -> Text -> Text
gapUnexplainedText lang amount = gapUnexplained (localeOf lang) amount


gapContributionsText :: Language -> Text
gapContributionsText = gapContributions . localeOf


waiverNotRequiredText :: Language -> Text
waiverNotRequiredText lang = waiverNotRequired (localeOf lang)


waiverUnobtainableText :: Language -> Text
waiverUnobtainableText lang = waiverUnobtainable (localeOf lang)


waiverNotYetObtainedText :: Language -> Text
waiverNotYetObtainedText lang = waiverNotYetObtained (localeOf lang)


waiverLostText :: Language -> Text
waiverLostText lang = waiverLost (localeOf lang)


waiverLegalExceptionText :: Language -> Text
waiverLegalExceptionText lang = waiverLegalException (localeOf lang)
