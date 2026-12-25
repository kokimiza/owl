{-# LANGUAGE TemplateHaskell #-}

-- | 文言：説明の見出しと、木の描き方（正本は @messages/traceability/explain/heading/@）。
module Interface.Catalog.Traceability.Explain.Heading
    ( traceHeadingText
    , graphHeadingText
    , explainHeadingText
    , provenanceHeadingText
    , gapsHeadingText
    , outgoingHeadingText
    , incomingHeadingText
    , noGapsText
    , noRelationsText
    , seenAboveText
    , truncatedText
    , arrowText
    , indentText
    , branchText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/traceability/explain/heading"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


traceHeadingText :: Language -> Text
traceHeadingText lang = traceHeading (localeOf lang)


graphHeadingText :: Language -> Text
graphHeadingText lang = graphHeading (localeOf lang)


explainHeadingText :: Language -> Text
explainHeadingText lang = explainHeading (localeOf lang)


provenanceHeadingText :: Language -> Text
provenanceHeadingText lang = provenanceHeading (localeOf lang)


gapsHeadingText :: Language -> Text
gapsHeadingText lang = gapsHeading (localeOf lang)


outgoingHeadingText :: Language -> Text
outgoingHeadingText lang = outgoingHeading (localeOf lang)


incomingHeadingText :: Language -> Text
incomingHeadingText lang = incomingHeading (localeOf lang)


noGapsText :: Language -> Text
noGapsText lang = noGaps (localeOf lang)


noRelationsText :: Language -> Text
noRelationsText lang = noRelations (localeOf lang)


seenAboveText :: Language -> Text -> Text
seenAboveText lang ref = seenAbove (localeOf lang) ref


truncatedText :: Language -> Int -> Text
truncatedText lang count = truncated (localeOf lang) count


arrowText :: Language -> Text
arrowText lang = arrow (localeOf lang)


indentText :: Language -> Text
indentText lang = indent (localeOf lang)


branchText :: Language -> Text
branchText lang = branch (localeOf lang)
