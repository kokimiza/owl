{-# LANGUAGE TemplateHaskell #-}

{- | 文言：期限（@owl deadlines@）。
文言の正本は @messages/cli/deadline/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Deadline
    ( adoptFailedText
    , adoptedText
    , completedText
    , noBookText
    , reopenedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/deadline"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


adoptFailedText :: Language -> Text -> Text
adoptFailedText lang p0 = adoptFailed (localeOf lang) p0


adoptedText :: Language -> Text -> Int -> Text
adoptedText lang version count = adopted (localeOf lang) count version


completedText :: Language -> Text -> Text
completedText lang p0 = completed (localeOf lang) p0


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


reopenedText :: Language -> Text -> Text
reopenedText lang p0 = reopened (localeOf lang) p0
