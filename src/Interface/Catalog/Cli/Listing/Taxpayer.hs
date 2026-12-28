{-# LANGUAGE TemplateHaskell #-}

-- | 文言：納税者の属性の値（正本は @messages/cli/listing/taxpayer/@）。
module Interface.Catalog.Cli.Listing.Taxpayer
    ( TaxpayerText (..)
    , taxpayerText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/listing/taxpayer"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 列の見出し・項目の名前・値の言葉・知らせ。
data TaxpayerText
    = BlueFiling
    | WhiteFiling
    | IndividualType
    | CorporationType
    | NonBusinessType
    | NotJudgedByBusinessRules
    | TaxableStatus
    | ExemptStatus
    | NotRegisteredInvoice
    | GeneralMethod
    | SimplifiedMethod
    | TwoTenthsMethod
    | ThreeTenthsMethod
    | MethodUndecided
    deriving stock (Eq, Show)


taxpayerText :: Language -> TaxpayerText -> Text
taxpayerText lang = \case
    BlueFiling -> cellBlueFiling locale
    WhiteFiling -> cellWhiteFiling locale
    IndividualType -> cellIndividualType locale
    CorporationType -> cellCorporationType locale
    NonBusinessType -> cellNonBusinessType locale
    NotJudgedByBusinessRules -> cellNotJudged locale
    TaxableStatus -> cellTaxableStatus locale
    ExemptStatus -> cellExemptStatus locale
    NotRegisteredInvoice -> cellNotRegisteredInvoice locale
    GeneralMethod -> cellGeneralMethod locale
    SimplifiedMethod -> cellSimplifiedMethod locale
    TwoTenthsMethod -> cellTwoTenthsMethod locale
    ThreeTenthsMethod -> cellThreeTenthsMethod locale
    MethodUndecided -> cellMethodUndecided locale
    where
        locale = localeOf lang
