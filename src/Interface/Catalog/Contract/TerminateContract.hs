{-# LANGUAGE TemplateHaskell #-}

{- | 文言：TerminateContract の入力欄。
文言の正本は @messages/contract/terminate-contract/@ の JSON 定義。
-}
module Interface.Catalog.Contract.TerminateContract
    ( terminateContractTitle
    , terminateContractFieldLabel
    , terminateContractDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.TerminateContract (TerminateContractField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/terminate-contract"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


terminateContractTitle :: Language -> Text
terminateContractTitle lang = title (localeOf lang)


terminateContractFieldLabel :: Language -> TerminateContractField -> Text
terminateContractFieldLabel lang = \case
    TerminateContractContract -> fieldTerminateContractContract (localeOf lang)
    TerminateContractTerminatedOn -> fieldTerminateContractTerminatedOn (localeOf lang)
    TerminateContractReason -> fieldTerminateContractReason (localeOf lang)


terminateContractDoneText :: Language -> Text -> Text
terminateContractDoneText lang = done (localeOf lang)
