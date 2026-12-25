{-# LANGUAGE TemplateHaskell #-}

-- | 文言：契約の一覧・候補・全体の注意（正本は @messages/contract/schedule/listing/@）。
module Interface.Catalog.Contract.Schedule.Listing
    ( sayListHeading
    , sayEmpty
    , sayNotFound
    , sayCandidates
    , sayCandidate
    , sayNoValue
    , sayFinished
    , sayNoteUnmatched
    , sayNoteUncertain
    , sayBroken
    , sayWarnOf
    , sayTotalOf
    , sayNotRecorded
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/listing"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayListHeading :: Language -> Text -> Text
sayListHeading lang p0 = listHeading (localeOf lang) p0


sayEmpty :: Language -> Text
sayEmpty lang = empty (localeOf lang)


sayNotFound :: Language -> Text -> Text
sayNotFound lang p0 = notFound (localeOf lang) p0


sayCandidates :: Language -> Text -> Text
sayCandidates lang p0 = candidates (localeOf lang) p0


-- | 引数：counterparty・id・title
sayCandidate :: Language -> Text -> Text -> Text -> Text
sayCandidate lang p0 p1 p2 = candidate (localeOf lang) p0 p1 p2


sayNoValue :: Language -> Text
sayNoValue lang = noValue (localeOf lang)


sayFinished :: Language -> Text
sayFinished lang = finished (localeOf lang)


sayNoteUnmatched :: Language -> Text
sayNoteUnmatched lang = noteUnmatched (localeOf lang)


sayNoteUncertain :: Language -> Text
sayNoteUncertain lang = noteUncertain (localeOf lang)


sayBroken :: Language -> Text -> Text
sayBroken lang p0 = broken (localeOf lang) p0


-- | 引数：id・warning
sayWarnOf :: Language -> Text -> Text -> Text
sayWarnOf lang p0 p1 = warnOf (localeOf lang) p0 p1


-- | 引数：balance・beyond・side・within
sayTotalOf :: Language -> Text -> Text -> Text -> Text -> Text
sayTotalOf lang p0 p1 p2 p3 = totalOf (localeOf lang) p0 p1 p2 p3


sayNotRecorded :: Language -> Text
sayNotRecorded lang = notRecorded (localeOf lang)
