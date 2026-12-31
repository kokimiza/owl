{-# LANGUAGE TemplateHaskell #-}

-- | 文言：値の抹消（設計書 9.15.3）（正本は @messages/cli/originals/redact/@）。
module Interface.Catalog.Cli.Originals.Redact
    ( erasureProgressText
    , redactNeedsConfirmationText
    , redactLimitsText
    , redactDeclaredText
    , redactDeletedText
    , redactRemainingText
    , redactPlannedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Query.OriginalPlacesView (ErasureProgress (..))


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals/redact", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


erasureProgressText :: Language -> ErasureProgress -> Text
erasureProgressText lang = \case
    SealedOriginal -> originalSealed (localeOf lang)
    DeletionConfirmed -> originalGone (localeOf lang)


redactNeedsConfirmationText :: Language -> Text
redactNeedsConfirmationText lang = redactNeedsConfirmation (localeOf lang)


redactLimitsText :: Language -> Text
redactLimitsText lang = redactLimits (localeOf lang)


redactDeclaredText :: Language -> Text -> Text
redactDeclaredText lang = redactDeclared (localeOf lang)


redactDeletedText :: Language -> Text
redactDeletedText lang = redactDeleted (localeOf lang)


redactRemainingText :: Language -> Text -> Text
redactRemainingText lang = redactRemaining (localeOf lang)


redactPlannedText :: Language -> Text
redactPlannedText lang = redactPlanned (localeOf lang)
