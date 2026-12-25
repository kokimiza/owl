{-# LANGUAGE TemplateHaskell #-}

{- | 文言：財務諸表の、科目ではない行の名前（設計書 6.17）。
文言の正本は @messages/reporting/figure/@ の JSON 定義。
-}
module Interface.Catalog.Reporting.Figure
    ( derivedLineText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Reporting (DerivedLine (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/reporting/figure"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


derivedLineText :: Language -> DerivedLine -> Text
derivedLineText lang = \case
    NetProfit -> netProfit locale
    RetainedEarnings -> retainedEarnings locale
    CurrentProfit -> currentProfit locale
    where
        locale = localeOf lang
