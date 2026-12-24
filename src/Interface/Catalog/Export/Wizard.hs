{-# LANGUAGE TemplateHaskell #-}

-- | 文言：出力ウィザード。文言の正本は @messages/export/wizard/@ の JSON 定義。
module Interface.Catalog.Export.Wizard
    ( WizardText (..)
    , wizardText
    , defaultDestinationName
    )
where

import Data.Text (Text)
import Haraglide.TH
    ( defaultSettings
    , haraglideDispatcher
    , settingsBaseLocale
    , settingsDirectory
    )

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/export/wizard"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data WizardText
    = Title
    | PurposeLabel
    | PeriodLabel
    | DestinationLabel
    | ConfirmLabel
    | PurposeAdvisor
    | PurposeInspection
    | PurposeInternal
    | PurposeReport
    | PurposeOther
    | PeriodAll
    | PeriodThisMonth
    | PeriodLastMonth
    | PeriodThisYear
    | PreviewTitle
    | RangeAll
    | Range Text Text
    | Rows Int
    | Plaintext
    | Missing Text
    | MissingNone
    | NeedsReview Int
    | CannotWrite Text
    | DestinationHint
    | ConfirmHint
    | WriteSucceeded Text Int
    | WroteFile Text
    | WriteFailed Text
    deriving stock (Eq, Show)


wizardText :: Language -> WizardText -> Text
wizardText lang value = case value of
    Title -> title locale
    PurposeLabel -> purposeLabel locale
    PeriodLabel -> periodLabel locale
    DestinationLabel -> destinationLabel locale
    ConfirmLabel -> confirmLabel locale
    PurposeAdvisor -> purposeAdvisor locale
    PurposeInspection -> purposeInspection locale
    PurposeInternal -> purposeInternal locale
    PurposeReport -> purposeReport locale
    PurposeOther -> purposeOther locale
    PeriodAll -> periodAll locale
    PeriodThisMonth -> periodThisMonth locale
    PeriodLastMonth -> periodLastMonth locale
    PeriodThisYear -> periodThisYear locale
    PreviewTitle -> previewTitle locale
    RangeAll -> rangeAll locale
    Range from to -> range locale from to
    Rows count -> rows locale count
    Plaintext -> plaintext locale
    Missing items -> missing locale items
    MissingNone -> missingNone locale
    NeedsReview count -> needsReview locale count
    CannotWrite reason -> cannotWrite locale reason
    DestinationHint -> destinationHint locale
    ConfirmHint -> confirmHint locale
    WriteSucceeded path count -> written locale count path
    WroteFile path -> writtenFile locale path
    WriteFailed reason -> failed locale reason
    where
        locale = localeOf lang


-- | 保存場所の既定のファイル名（目的ごと。帳簿フォルダの外に置く）。
defaultDestinationName :: Int -> Text
defaultDestinationName = \case
    0 -> "owl-advisor.csv"
    1 -> "owl-inspection.txt"
    2 -> "owl-journal.csv"
    3 -> "owl-report.csv"
    _ -> "owl-export.hledger"
