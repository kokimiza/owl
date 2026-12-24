{-# LANGUAGE TemplateHaskell #-}

{- | 文言：CompleteDeadline の入力欄。
文言の正本は @messages/deadline/complete-deadline/@ の JSON 定義。
-}
module Interface.Catalog.Deadline.CompleteDeadline
    ( completeDeadlineTitle
    , completeDeadlineFieldLabel
    , completeDeadlineDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Deadline.CompleteDeadline (CompleteDeadlineField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/deadline/complete-deadline"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


completeDeadlineTitle :: Language -> Text
completeDeadlineTitle lang = title (localeOf lang)


completeDeadlineFieldLabel :: Language -> CompleteDeadlineField -> Text
completeDeadlineFieldLabel lang = \case
    CompleteDeadlineDeadline -> fieldCompleteDeadlineDeadline (localeOf lang)
    CompleteDeadlineCompletedOn -> fieldCompleteDeadlineCompletedOn (localeOf lang)
    CompleteDeadlineNote -> fieldCompleteDeadlineNote (localeOf lang)


completeDeadlineDoneText :: Language -> Text -> Text
completeDeadlineDoneText lang = done (localeOf lang)
