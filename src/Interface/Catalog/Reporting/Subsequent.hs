{-# LANGUAGE TemplateHaskell #-}

{- | 文言：後発事象の日付の関係（FR-RPT-027、設計書 6.17.9）。
文言の正本は @messages/reporting/subsequent/@ の JSON 定義。
-}
module Interface.Catalog.Reporting.Subsequent
    ( SubsequentText (..)
    , subsequentText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/reporting/subsequent"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数は、文の中に出る順
data SubsequentText
    = -- | 報告版・表題
      SubsequentHeading Text Text
    | -- | 決算日・承認日
      ApprovedRange Text Text
    | -- | 決算日
      OpenRange Text
    | NoEvents
    | EventColumn
    | RelationColumn
    | DateColumn
    | LabelColumn
    | AmountColumn
    | StatusColumn
    | NoValue
    | OccurredWord
    | KnownWord
    | KnownDefaultWord
    | NotClassifiedNote
    | NotBalanceSheet Text
    | MissingReport Text
    | AsApprovedNote Text
    | SinceHeading
    | MovedLine Text Text Text
    | RetractedLine Text
    | RevisedLine Text
    | FoundLine Text Text Text
    | NotReproduced Text
    deriving stock (Eq, Show)


subsequentText :: Language -> SubsequentText -> Text
subsequentText lang = \case
    SubsequentHeading a b -> heading locale a b
    ApprovedRange a b -> range locale a b
    OpenRange a -> openRange locale a
    NoEvents -> none locale
    EventColumn -> eventColumn locale
    RelationColumn -> relationColumn locale
    DateColumn -> dateColumn locale
    LabelColumn -> labelColumn locale
    AmountColumn -> amountColumn locale
    StatusColumn -> statusColumn locale
    NoValue -> noValue locale
    OccurredWord -> occurred locale
    KnownWord -> known locale
    KnownDefaultWord -> knownDefault locale
    NotClassifiedNote -> notClassified locale
    NotBalanceSheet a -> notBalanceSheet locale a
    MissingReport a -> missing locale a
    AsApprovedNote a -> asApproved locale a
    SinceHeading -> sinceHeading locale
    MovedLine a b c -> moved locale a b c
    RetractedLine a -> retracted locale a
    RevisedLine a -> revised locale a
    FoundLine a b c -> found locale a b c
    NotReproduced a -> notReproduced locale a
    where
        locale = localeOf lang
