{-# LANGUAGE TemplateHaskell #-}

-- | 文言：項目の名前（正本は @messages/traceability/explain/label/@）。
module Interface.Catalog.Traceability.Explain.Label
    ( amountLabelText
    , dateLabelText
    , statusLabelText
    , recordedInLabelText
    , endedInLabelText
    , reasonLabelText
    , routineReasonText
    , policyLabelText
    , calculationLabelText
    , actorLabelText
    , decidedOnLabelText
    , effectiveOnLabelText
    , subjectsLabelText
    , factsLabelText
    , journalsLabelText
    , evidenceLabelText
    , contributionsLabelText
    , debitLabelText
    , creditLabelText
    , unexplainedLabelText
    , originalLabelText
    , settledLabelText
    , remainingLabelText
    , allRecordsText
    , countedPeriodText
    , asOfLabelText
    , effectsLabelText
    , childrenLabelText
    , specLabelText
    , kindLabelText
    , treatmentLabelText
    , basisLabelText
    , estimatesLabelText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/label"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


amountLabelText :: Language -> Text
amountLabelText lang = amountLabel (localeOf lang)


dateLabelText :: Language -> Text
dateLabelText lang = dateLabel (localeOf lang)


statusLabelText :: Language -> Text
statusLabelText lang = statusLabel (localeOf lang)


recordedInLabelText :: Language -> Text
recordedInLabelText lang = recordedInLabel (localeOf lang)


endedInLabelText :: Language -> Text
endedInLabelText lang = endedInLabel (localeOf lang)


reasonLabelText :: Language -> Text
reasonLabelText lang = reasonLabel (localeOf lang)


-- | 方針が定める定型の処理を理由にした判断の、理由の文。
routineReasonText :: Language -> Text -> Text -> Text
routineReasonText lang policy treatment = routineReason (localeOf lang) policy treatment


policyLabelText :: Language -> Text
policyLabelText lang = policyLabel (localeOf lang)


calculationLabelText :: Language -> Text
calculationLabelText lang = calculationLabel (localeOf lang)


actorLabelText :: Language -> Text
actorLabelText lang = actorLabel (localeOf lang)


decidedOnLabelText :: Language -> Text
decidedOnLabelText lang = decidedOnLabel (localeOf lang)


effectiveOnLabelText :: Language -> Text
effectiveOnLabelText lang = effectiveOnLabel (localeOf lang)


subjectsLabelText :: Language -> Text
subjectsLabelText lang = subjectsLabel (localeOf lang)


factsLabelText :: Language -> Text
factsLabelText lang = factsLabel (localeOf lang)


journalsLabelText :: Language -> Text
journalsLabelText lang = journalsLabel (localeOf lang)


evidenceLabelText :: Language -> Text
evidenceLabelText lang = evidenceLabel (localeOf lang)


contributionsLabelText :: Language -> Text
contributionsLabelText lang = contributionsLabel (localeOf lang)


debitLabelText :: Language -> Text
debitLabelText lang = debitLabel (localeOf lang)


creditLabelText :: Language -> Text
creditLabelText lang = creditLabel (localeOf lang)


unexplainedLabelText :: Language -> Text
unexplainedLabelText lang = unexplainedLabel (localeOf lang)


originalLabelText :: Language -> Text
originalLabelText lang = originalLabel (localeOf lang)


settledLabelText :: Language -> Text
settledLabelText lang = settledLabel (localeOf lang)


remainingLabelText :: Language -> Text
remainingLabelText lang = remainingLabel (localeOf lang)


-- | 時点を指定せず、すべての記録で計算したこと。
allRecordsText :: Language -> Text
allRecordsText lang = allRecords (localeOf lang)


countedPeriodText :: Language -> Text -> Text -> Text
countedPeriodText lang from to = countedPeriod (localeOf lang) from to


asOfLabelText :: Language -> Text
asOfLabelText lang = asOfLabel (localeOf lang)


effectsLabelText :: Language -> Text
effectsLabelText lang = effectsLabel (localeOf lang)


childrenLabelText :: Language -> Text
childrenLabelText lang = childrenLabel (localeOf lang)


specLabelText :: Language -> Text
specLabelText lang = specLabel (localeOf lang)


kindLabelText :: Language -> Text
kindLabelText lang = kindLabel (localeOf lang)


treatmentLabelText :: Language -> Text
treatmentLabelText lang = treatmentLabel (localeOf lang)


basisLabelText :: Language -> Text
basisLabelText lang = basisLabel (localeOf lang)


estimatesLabelText :: Language -> Text
estimatesLabelText lang = estimatesLabel (localeOf lang)
