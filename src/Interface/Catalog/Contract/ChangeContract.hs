{-# LANGUAGE TemplateHaskell #-}

{- | 文言：ChangeContract の入力欄。
文言の正本は @messages/contract/change-contract/@ の JSON 定義。
-}
module Interface.Catalog.Contract.ChangeContract
    ( changeContractTitle
    , changeContractFieldLabel
    , changeContractDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.ChangeContract (ChangeContractField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/change-contract"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


changeContractTitle :: Language -> Text
changeContractTitle lang = title (localeOf lang)


changeContractFieldLabel :: Language -> ChangeContractField -> Text
changeContractFieldLabel lang = \case
    ChangeContractContract -> fieldChangeContractContract (localeOf lang)
    ChangeContractTitle -> fieldChangeContractTitle (localeOf lang)
    ChangeContractKind -> fieldChangeContractKind (localeOf lang)
    ChangeContractCounterparty -> fieldChangeContractCounterparty (localeOf lang)
    ChangeContractStartsOn -> fieldChangeContractStartsOn (localeOf lang)
    ChangeContractEndsOn -> fieldChangeContractEndsOn (localeOf lang)
    ChangeContractRenewal -> fieldChangeContractRenewal (localeOf lang)
    ChangeContractRenewalMonths -> fieldChangeContractRenewalMonths (localeOf lang)
    ChangeContractNoticeDays -> fieldChangeContractNoticeDays (localeOf lang)
    ChangeContractAmount -> fieldChangeContractAmount (localeOf lang)
    ChangeContractCycleMonths -> fieldChangeContractCycleMonths (localeOf lang)
    ChangeContractFirstPayment -> fieldChangeContractFirstPayment (localeOf lang)
    ChangeContractNote -> fieldChangeContractNote (localeOf lang)
    ChangeContractReason -> fieldChangeContractReason (localeOf lang)


changeContractDoneText :: Language -> Text -> Text
changeContractDoneText lang = done (localeOf lang)
