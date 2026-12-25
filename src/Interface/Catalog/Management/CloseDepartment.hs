{-# LANGUAGE TemplateHaskell #-}

{- | 文言：部門の閉鎖（FR-MGT-002）。
文言の正本は @messages/management/close-department/@ の JSON 定義。
-}
module Interface.Catalog.Management.CloseDepartment
    ( closeDepartmentTitle
    , closeDepartmentFieldLabel
    , closeDepartmentDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Management.CloseDepartment (CloseDepartmentField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/close-department"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


closeDepartmentTitle :: Language -> Text
closeDepartmentTitle = title . localeOf


closeDepartmentFieldLabel :: Language -> CloseDepartmentField -> Text
closeDepartmentFieldLabel lang = \case
    CloseDepartmentDepartment -> fieldDepartment (localeOf lang)
    CloseDepartmentLastDay -> fieldLastDay (localeOf lang)
    CloseDepartmentReason -> fieldReason (localeOf lang)


closeDepartmentDoneText :: Language -> Text -> Text
closeDepartmentDoneText = done . localeOf
