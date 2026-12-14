{-# LANGUAGE TemplateHaskell #-}

{- | 文言：同期のプロセス（@owl serve@・@owl sync@）。
文言の正本は @messages/cli/sync/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Sync
    ( runningText
    , notRunningText
    , endedUnaskedText
    , statusUnreadableText
    , statusNotYetText
    , authenticatedPeerText
    , notSyncedYetText
    , startedText
    , stoppedText
    , nothingToStopText
    , noBookText
    , alreadyServingText
    , gaveUpText
    , startUnconfirmedText
    , startFailedText
    , stopUnconfirmedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sync"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 開始した時刻、今の状態になった時刻の順に受け取る（生成された関数の引数は、名前の順に並ぶ）。
runningText :: Language -> Text -> Text -> Text
runningText lang startedAt changedAt = running (localeOf lang) changedAt startedAt


notRunningText :: Language -> Text
notRunningText lang = notRunning (localeOf lang)


endedUnaskedText :: Language -> Text -> Text
endedUnaskedText lang = endedUnasked (localeOf lang)


statusUnreadableText :: Language -> Text
statusUnreadableText lang = statusUnreadable (localeOf lang)


statusNotYetText :: Language -> Text
statusNotYetText lang = statusNotYet (localeOf lang)


authenticatedPeerText :: Language -> Text -> Text
authenticatedPeerText lang = authenticatedPeer (localeOf lang)


notSyncedYetText :: Language -> Text
notSyncedYetText lang = notSyncedYet (localeOf lang)


startedText :: Language -> Text
startedText lang = started (localeOf lang)


stoppedText :: Language -> Text
stoppedText lang = stopped (localeOf lang)


nothingToStopText :: Language -> Text
nothingToStopText lang = nothingToStop (localeOf lang)


noBookText :: Language -> Text -> Text
noBookText lang = noBook (localeOf lang)


alreadyServingText :: Language -> Text
alreadyServingText lang = alreadyServing (localeOf lang)


gaveUpText :: Language -> Text
gaveUpText lang = gaveUp (localeOf lang)


startUnconfirmedText :: Language -> Text
startUnconfirmedText lang = startUnconfirmed (localeOf lang)


startFailedText :: Language -> Text
startFailedText lang = startFailed (localeOf lang)


stopUnconfirmedText :: Language -> Text
stopUnconfirmedText lang = stopUnconfirmed (localeOf lang)
