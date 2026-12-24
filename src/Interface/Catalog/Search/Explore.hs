{-# LANGUAGE TemplateHaskell #-}

{- | 文言：探索検索（@owl explore@、要件定義 8.31）。内部の部品名は出さない（FR-SRH-002）。
文言の正本は @messages/search/explore/@ の JSON 定義。
-}
module Interface.Catalog.Search.Explore
    ( approximateText
    , rebuiltText
    , noHitsText
    , evidenceLabelText
    , journalLabelText
    , scoreLabelText
    , emptyQueryText
    , queryTooLongText
    , queryControlText
    , limitRangeText
    , missingText
    , untrustedText
    , stoppedText
    , rejectedText
    , stillWorksText
    , noBookText
    , currentText
    , titleText
    , queryLabelText
    , noAnswerText
    , preparingText
    , notReadyText
    , scopeText
    , scoreMeaningText
    , selectedMarkText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/search/explore", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


approximateText
    , noHitsText
    , evidenceLabelText
    , journalLabelText
    , scoreLabelText
    , scopeText
    , scoreMeaningText
    , selectedMarkText
        :: Language -> Text
scopeText = scope . localeOf
scoreMeaningText = scoreMeaning . localeOf
selectedMarkText = selectedMark . localeOf
approximateText = approximate . localeOf
noHitsText = noHits . localeOf
evidenceLabelText = evidenceLabel . localeOf
journalLabelText = journalLabel . localeOf
scoreLabelText = scoreLabel . localeOf


rebuiltText, currentText :: Language -> Int -> Text
rebuiltText = rebuilt . localeOf
currentText = current . localeOf


titleText, queryLabelText, noAnswerText :: Language -> Text
titleText = title . localeOf
queryLabelText = queryLabel . localeOf
noAnswerText = noAnswer . localeOf


-- | 索引に加えた件数と対象の件数。
preparingText, notReadyText :: Language -> Int -> Int -> Text
preparingText = preparing . localeOf
notReadyText = notReady . localeOf


emptyQueryText, queryControlText :: Language -> Text
emptyQueryText = emptyQuery . localeOf
queryControlText = queryControl . localeOf


queryTooLongText, limitRangeText :: Language -> Int -> Text
queryTooLongText = queryTooLong . localeOf
limitRangeText = limitRange . localeOf


missingText
    , untrustedText
    , stoppedText
    , rejectedText
    , stillWorksText
    , noBookText
        :: Language -> Text
missingText = missing . localeOf
untrustedText = untrusted . localeOf
stoppedText = stopped . localeOf
rejectedText = rejected . localeOf
stillWorksText = stillWorks . localeOf
noBookText = noBook . localeOf
