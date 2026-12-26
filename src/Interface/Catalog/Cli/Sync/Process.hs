{-# LANGUAGE TemplateHaskell #-}

-- | 文言：同期のプロセスの状態と、起動・停止（設計書 9.9.1）（正本は @messages/cli/sync/process/@）。
module Interface.Catalog.Cli.Sync.Process
    ( runningText
    , notRunningText
    , endedUnaskedText
    , statusUnreadableText
    , statusNotYetText
    , authenticatedPeerText
    , startedText
    , stoppedText
    , nothingToStopText
    , noBookText
    , alreadyServingText
    , gaveUpText
    , startUnconfirmedText
    , startFailedText
    , stopUnconfirmedText
    , lastActivityText
    , lastActivityUnknownText
    , unsyncedExactText
    , unsyncedUnknownText
    , unsyncedAtLeastText
    , quarantineCountsText
    , conflictYesText
    , conflictNoText
    , tooLargeText
    , conflictUnknownText
    , countsUnknownText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sync/process"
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


lastActivityText :: Language -> Text -> Text
lastActivityText lang = lastActivity (localeOf lang)


lastActivityUnknownText :: Language -> Text
lastActivityUnknownText lang = lastActivityUnknown (localeOf lang)


unsyncedExactText :: Language -> Int -> Text
unsyncedExactText lang = unsyncedExact (localeOf lang)


unsyncedUnknownText :: Language -> Text
unsyncedUnknownText lang = unsyncedUnknown (localeOf lang)


unsyncedAtLeastText :: Language -> Int -> Text
unsyncedAtLeastText lang = unsyncedAtLeast (localeOf lang)


quarantineCountsText :: Language -> Int -> Int -> Int -> Text
quarantineCountsText = \lang waiting total rejected -> quarantineCounts (localeOf lang) rejected total waiting


conflictYesText :: Language -> Int -> Text
conflictYesText lang = conflictYes (localeOf lang)


-- | 記録の ID の並び
tooLargeText :: Language -> Text -> Text
tooLargeText lang = tooLarge (localeOf lang)


conflictNoText :: Language -> Text
conflictNoText lang = conflictNo (localeOf lang)


conflictUnknownText :: Language -> Text
conflictUnknownText lang = conflictUnknown (localeOf lang)


countsUnknownText :: Language -> Text
countsUnknownText lang = countsUnknown (localeOf lang)
