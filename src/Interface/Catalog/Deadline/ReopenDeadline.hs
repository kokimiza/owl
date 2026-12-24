{-# LANGUAGE TemplateHaskell #-}

{- | 文言：ReopenDeadline の入力欄。
文言の正本は @messages/deadline/reopen-deadline/@ の JSON 定義。
-}
module Interface.Catalog.Deadline.ReopenDeadline
    ( reopenDeadlineTitle
    , reopenDeadlineFieldLabel
    , reopenDeadlineDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Deadline.ReopenDeadline (ReopenDeadlineField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/deadline/reopen-deadline"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


reopenDeadlineTitle :: Language -> Text
reopenDeadlineTitle lang = title (localeOf lang)


reopenDeadlineFieldLabel :: Language -> ReopenDeadlineField -> Text
reopenDeadlineFieldLabel lang = \case
    ReopenDeadlineDeadline -> fieldReopenDeadlineDeadline (localeOf lang)
    ReopenDeadlineReason -> fieldReopenDeadlineReason (localeOf lang)


reopenDeadlineDoneText :: Language -> Text -> Text
reopenDeadlineDoneText lang = done (localeOf lang)
