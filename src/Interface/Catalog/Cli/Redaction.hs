{-# LANGUAGE TemplateHaskell #-}

{- | 文言：記録した自由記述の値の抹消（@owl redact@、設計書 9.15.3）。
文言の正本は @messages/cli/redaction/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Redaction
    ( RedactionText (..)
    , redactionText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/redaction"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数は、文言に現れる順。
data RedactionText
    = NoBookText
    | BookEntryText
    | SideNoteText
    | ErasedText
    | ValueLineText Text Int Text Text Text
    | NoValuesText
    | HowToEraseText
    | UnknownNumberText Text Int
    | PlannedText
    | SideNoteWarningText
    | SameTextText
    | NeedsConfirmationText
    | LimitsText
    | DeclaredText Int
    | PendingText
    | RetainedUntilText Int Text Text
    | RetentionUnknownText Int Text
    deriving stock (Eq, Show)


redactionText :: Language -> RedactionText -> Text
redactionText lang = \case
    NoBookText -> noBook locale
    BookEntryText -> bookEntry locale
    SideNoteText -> sideNote locale
    ErasedText -> erased locale
    ValueLineText tx number field nature text -> valueLine locale field nature number text tx
    NoValuesText -> noValues locale
    HowToEraseText -> howToErase locale
    UnknownNumberText tx number -> unknownNumber locale number tx
    PlannedText -> planned locale
    SideNoteWarningText -> sideNoteWarning locale
    SameTextText -> sameText locale
    NeedsConfirmationText -> needsConfirmation locale
    LimitsText -> limits locale
    DeclaredText count -> declared locale count
    PendingText -> pending locale
    RetainedUntilText number day until' -> retainedUntil locale day number until'
    RetentionUnknownText number day -> retentionUnknown locale day number
    where
        locale = localeOf lang
