{-# LANGUAGE TemplateHaskell #-}

-- | 文言：照会の対象を決められない理由（正本は @messages/traceability/explain/failure/@）。
module Interface.Catalog.Traceability.Explain.Failure
    ( noBookText
    , unknownReferenceText
    , ambiguousReferenceText
    , malformedReferenceText
    , invalidQueryText
    , notOpenItemText
    , unknownNodeText
    , historyInvalidText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/failure"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


unknownReferenceText :: Language -> Text -> Text
unknownReferenceText lang reference = unknownReference (localeOf lang) reference


ambiguousReferenceText :: Language -> Text -> Text -> Text
ambiguousReferenceText lang reference candidates = ambiguousReference (localeOf lang) reference candidates


malformedReferenceText :: Language -> Text -> Text
malformedReferenceText lang reference = malformedReference (localeOf lang) reference


invalidQueryText :: Language -> Text -> Text
invalidQueryText lang detail = invalidQuery (localeOf lang) detail


notOpenItemText :: Language -> Text -> Text
notOpenItemText lang reference = notOpenItem (localeOf lang) reference


unknownNodeText :: Language -> Text -> Text
unknownNodeText lang reference = unknownNode (localeOf lang) reference


historyInvalidText :: Language -> Text -> Text
historyInvalidText lang detail = historyInvalid (localeOf lang) detail
