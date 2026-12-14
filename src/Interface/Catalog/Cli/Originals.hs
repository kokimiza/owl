{-# LANGUAGE TemplateHaskell #-}

module Interface.Catalog.Cli.Originals
    ( confirmOriginalsText
    , cancelledExportText
    , checkDiskText
    , badReferenceText
    , noDecisionText
    , practiceLabelText
    , priorDecisionText
    , pastObservationText
    , staleIndexText
    , noIndexText
    , orphanLabelText
    , rowsLabelText
    , noBookText
    , unknownFieldText
    , checkResultText
    , missingSourceText
    , indexCreatedText
    , currentIndexText
    , alreadyAddedText
    , verifiedRowsText
    , noLocationText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


confirmOriginalsText :: Language -> Text
confirmOriginalsText lang = confirmOriginals (localeOf lang)


cancelledExportText :: Language -> Text
cancelledExportText lang = cancelledExport (localeOf lang)


checkDiskText :: Language -> Text
checkDiskText lang = checkDisk (localeOf lang)


badReferenceText :: Language -> Text
badReferenceText lang = badReference (localeOf lang)


noDecisionText :: Language -> Text
noDecisionText lang = noDecision (localeOf lang)


practiceLabelText :: Language -> Text
practiceLabelText lang = practiceLabel (localeOf lang)


priorDecisionText :: Language -> Text
priorDecisionText lang = priorDecision (localeOf lang)


pastObservationText :: Language -> Text
pastObservationText lang = pastObservation (localeOf lang)


staleIndexText :: Language -> Text
staleIndexText lang = staleIndex (localeOf lang)


noIndexText :: Language -> Text
noIndexText lang = noIndex (localeOf lang)


orphanLabelText :: Language -> Text
orphanLabelText lang = orphanLabel (localeOf lang)


rowsLabelText :: Language -> Text
rowsLabelText lang = rowsLabel (localeOf lang)


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


unknownFieldText :: Language -> Text
unknownFieldText lang = unknownField (localeOf lang)


checkResultText :: Language -> Text
checkResultText lang = checkResult (localeOf lang)


missingSourceText :: Language -> Text
missingSourceText lang = missingSource (localeOf lang)


indexCreatedText :: Language -> Text
indexCreatedText lang = indexCreated (localeOf lang)


currentIndexText :: Language -> Text
currentIndexText lang = currentIndex (localeOf lang)


alreadyAddedText :: Language -> Text
alreadyAddedText lang = alreadyAdded (localeOf lang)


verifiedRowsText :: Language -> Text
verifiedRowsText lang = verifiedRows (localeOf lang)


noLocationText :: Language -> Text
noLocationText lang = noLocation (localeOf lang)
