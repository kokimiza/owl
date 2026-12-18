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
    , fetchDoneText
    , fetchAlreadyLocalText
    , fetchBadEvidenceText
    , fetchBadPeerText
    , fetchAmbiguousPeerText
    , fetchBadAddressText
    , fetchNoBookText
    , fetchNotFoundText
    , fetchPeerUnavailableText
    , fetchNoCandidateText
    , fetchNotPermittedText
    , fetchEngineUnavailableText
    , fetchTimedOutText
    , fetchRefusedText
    , fetchRefusedUnreadableText
    , fetchRefusedPermissionText
    , fetchRefusedMissingText
    , fetchRefusedOffsetText
    , fetchRefusedCryptoText
    , fetchRefusedOtherText
    , fetchInvalidPieceText
    , fetchDecryptFailedText
    , fetchHashMismatchText
    , fetchFailedText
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


fetchDoneText :: Language -> Text -> Text -> Int -> Text
fetchDoneText = \lang evidence peer bytes -> fetchDone (localeOf lang) bytes evidence peer


fetchAlreadyLocalText :: Language -> Text -> Int -> Text
fetchAlreadyLocalText = \lang evidence bytes -> fetchAlreadyLocal (localeOf lang) bytes evidence


fetchBadEvidenceText :: Language -> Text -> Text
fetchBadEvidenceText lang = fetchBadEvidence (localeOf lang)


fetchBadPeerText :: Language -> Text -> Text
fetchBadPeerText lang = fetchBadPeer (localeOf lang)


fetchAmbiguousPeerText :: Language -> Text -> Text
fetchAmbiguousPeerText lang = fetchAmbiguousPeer (localeOf lang)


fetchBadAddressText :: Language -> Text -> Text
fetchBadAddressText lang = fetchBadAddress (localeOf lang)


fetchNoBookText :: Language -> Text
fetchNoBookText lang = fetchNoBook (localeOf lang)


fetchNotFoundText :: Language -> Text -> Text
fetchNotFoundText lang = fetchNotFound (localeOf lang)


fetchPeerUnavailableText :: Language -> Text -> Text
fetchPeerUnavailableText lang = fetchPeerUnavailable (localeOf lang)


fetchNoCandidateText :: Language -> Text
fetchNoCandidateText lang = fetchNoCandidate (localeOf lang)


fetchNotPermittedText :: Language -> Text
fetchNotPermittedText lang = fetchNotPermitted (localeOf lang)


fetchEngineUnavailableText :: Language -> Text -> Text
fetchEngineUnavailableText lang = fetchEngineUnavailable (localeOf lang)


fetchTimedOutText :: Language -> Text
fetchTimedOutText lang = fetchTimedOut (localeOf lang)


fetchRefusedText :: Language -> Text -> Text -> Text
fetchRefusedText lang = fetchRefused (localeOf lang)


fetchRefusedUnreadableText :: Language -> Text
fetchRefusedUnreadableText lang = fetchRefusedUnreadable (localeOf lang)


fetchRefusedPermissionText :: Language -> Text
fetchRefusedPermissionText lang = fetchRefusedPermission (localeOf lang)


fetchRefusedMissingText :: Language -> Text
fetchRefusedMissingText lang = fetchRefusedMissing (localeOf lang)


fetchRefusedOffsetText :: Language -> Text
fetchRefusedOffsetText lang = fetchRefusedOffset (localeOf lang)


fetchRefusedCryptoText :: Language -> Text
fetchRefusedCryptoText lang = fetchRefusedCrypto (localeOf lang)


fetchRefusedOtherText :: Language -> Int -> Text
fetchRefusedOtherText lang = fetchRefusedOther (localeOf lang)


fetchInvalidPieceText :: Language -> Text
fetchInvalidPieceText lang = fetchInvalidPiece (localeOf lang)


fetchDecryptFailedText :: Language -> Text
fetchDecryptFailedText lang = fetchDecryptFailed (localeOf lang)


fetchHashMismatchText :: Language -> Text
fetchHashMismatchText lang = fetchHashMismatch (localeOf lang)


fetchFailedText :: Language -> Text -> Text
fetchFailedText lang = fetchFailed (localeOf lang)
