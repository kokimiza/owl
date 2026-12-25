{-# LANGUAGE TemplateHaskell #-}

{- | 文言：契約台帳（@owl contract@）。
文言の正本は @messages/cli/contract/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Contract
    ( addedText
    , changedText
    , linkedText
    , noBookText
    , notFoundText
    , terminatedText
    , unlinkedText
    , termsAgreedText
    , termsAmendedText
    , prepaidText
    , settledText
    , matchedText
    , unmatchedText
    , scheduleStatedText
    , scheduleWithdrawnText
    , scheduleUnreadableText
    , scheduleHeaderText
    , scheduleRowText
    , scheduleEmptyText
    , accruedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/contract"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


addedText :: Language -> Text -> Text
addedText lang p0 = added (localeOf lang) p0


changedText :: Language -> Text -> Text
changedText lang p0 = changed (localeOf lang) p0


linkedText :: Language -> Text -> Text
linkedText lang p0 = linked (localeOf lang) p0


noBookText :: Language -> Text
noBookText lang = noBook (localeOf lang)


notFoundText :: Language -> Text -> Text
notFoundText lang p0 = notFound (localeOf lang) p0


terminatedText :: Language -> Text -> Text
terminatedText lang p0 = terminated (localeOf lang) p0


unlinkedText :: Language -> Text -> Text
unlinkedText lang p0 = unlinked (localeOf lang) p0


termsAgreedText :: Language -> Text -> Text
termsAgreedText lang p0 = termsAgreed (localeOf lang) p0


termsAmendedText :: Language -> Text -> Text
termsAmendedText lang p0 = termsAmended (localeOf lang) p0


prepaidText :: Language -> Text -> Text
prepaidText lang p0 = prepaid (localeOf lang) p0


-- | 下書きの仕訳、契約の順に受け取る。
settledText, accruedText :: Language -> Text -> Text -> Text
settledText lang = settled (localeOf lang)
accruedText lang = accrued (localeOf lang)


matchedText, unmatchedText :: Language -> Text -> Text
matchedText lang = matched (localeOf lang)
unmatchedText lang = unmatched (localeOf lang)


-- | 番号、契約の順に受け取る。
scheduleStatedText :: Language -> Int -> Text -> Text
scheduleStatedText lang n contract = scheduleStated (localeOf lang) contract n


scheduleWithdrawnText :: Language -> Text -> Text
scheduleWithdrawnText lang = scheduleWithdrawn (localeOf lang)


scheduleUnreadableText, scheduleHeaderText, scheduleEmptyText :: Language -> Text
scheduleUnreadableText = scheduleUnreadable . localeOf
scheduleHeaderText = scheduleHeader . localeOf
scheduleEmptyText = scheduleEmpty . localeOf


scheduleRowText :: Language -> Int -> Text
scheduleRowText lang = scheduleRow (localeOf lang)
