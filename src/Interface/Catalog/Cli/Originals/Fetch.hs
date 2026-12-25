{-# LANGUAGE TemplateHaskell #-}

-- | 文言：端末からの原本の取得（設計書 9.11.8）（正本は @messages/cli/originals/fetch/@）。
module Interface.Catalog.Cli.Originals.Fetch
    ( fetchDoneText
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
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals/fetch", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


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
