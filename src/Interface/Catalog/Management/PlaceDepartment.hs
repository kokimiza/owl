{-# LANGUAGE TemplateHaskell #-}

{- | 文言：部門の位置の変更：一つの部門の上の部門を変えた階層の版を採用する（FR-MGT-002、MG6）。
文言の正本は @messages/management/place-department/@ の JSON 定義。
-}
module Interface.Catalog.Management.PlaceDepartment
    ( placeDepartmentTitle
    , placeDepartmentFieldLabel
    , placeDepartmentDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Management.PlaceDepartment (PlaceDepartmentField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/place-department"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


placeDepartmentTitle :: Language -> Text
placeDepartmentTitle = title . localeOf


placeDepartmentFieldLabel :: Language -> PlaceDepartmentField -> Text
placeDepartmentFieldLabel lang = \case
    PlaceDepartmentDepartment -> fieldDepartment (localeOf lang)
    PlaceDepartmentParent -> fieldParent (localeOf lang)
    PlaceDepartmentFrom -> fieldFrom (localeOf lang)
    PlaceDepartmentReason -> fieldReason (localeOf lang)


placeDepartmentDoneText :: Language -> Text -> Text
placeDepartmentDoneText = done . localeOf
