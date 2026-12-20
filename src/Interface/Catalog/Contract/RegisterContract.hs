{-# LANGUAGE TemplateHaskell #-}

{- | 文言：RegisterContract の入力欄。
文言の正本は @messages/contract/register-contract/@ の JSON 定義。
-}
module Interface.Catalog.Contract.RegisterContract
    ( registerContractTitle
    , registerContractFieldLabel
    , registerContractDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.RegisterContract (RegisterContractField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/register-contract"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


registerContractTitle :: Language -> Text
registerContractTitle lang = title (localeOf lang)


registerContractFieldLabel :: Language -> RegisterContractField -> Text
registerContractFieldLabel lang = \case
    RegisterContractTitle -> fieldRegisterContractTitle (localeOf lang)
    RegisterContractKind -> fieldRegisterContractKind (localeOf lang)
    RegisterContractCounterparty -> fieldRegisterContractCounterparty (localeOf lang)
    RegisterContractStartsOn -> fieldRegisterContractStartsOn (localeOf lang)
    RegisterContractEndsOn -> fieldRegisterContractEndsOn (localeOf lang)
    RegisterContractRenewal -> fieldRegisterContractRenewal (localeOf lang)
    RegisterContractRenewalMonths -> fieldRegisterContractRenewalMonths (localeOf lang)
    RegisterContractNoticeDays -> fieldRegisterContractNoticeDays (localeOf lang)
    RegisterContractAmount -> fieldRegisterContractAmount (localeOf lang)
    RegisterContractCycleMonths -> fieldRegisterContractCycleMonths (localeOf lang)
    RegisterContractFirstPayment -> fieldRegisterContractFirstPayment (localeOf lang)
    RegisterContractNote -> fieldRegisterContractNote (localeOf lang)


registerContractDoneText :: Language -> Text -> Text
registerContractDoneText lang = done (localeOf lang)
