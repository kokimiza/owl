{-# LANGUAGE TemplateHaskell #-}

{- | 文言：部門の登録（FR-MGT-002）。
文言の正本は @messages/management/register-department/@ の JSON 定義。
-}
module Interface.Catalog.Management.RegisterDepartment
    ( registerDepartmentTitle
    , registerDepartmentFieldLabel
    , registerDepartmentDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Management.RegisterDepartment (RegisterDepartmentField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/register-department"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


registerDepartmentTitle :: Language -> Text
registerDepartmentTitle = title . localeOf


registerDepartmentFieldLabel :: Language -> RegisterDepartmentField -> Text
registerDepartmentFieldLabel lang = \case
    RegisterDepartmentCode -> fieldCode (localeOf lang)
    RegisterDepartmentName -> fieldName (localeOf lang)
    RegisterDepartmentOpenedOn -> fieldOpenedOn (localeOf lang)


registerDepartmentDoneText :: Language -> Text -> Text
registerDepartmentDoneText = done . localeOf
