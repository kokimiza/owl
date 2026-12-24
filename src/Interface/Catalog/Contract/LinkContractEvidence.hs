{-# LANGUAGE TemplateHaskell #-}

{- | 文言：LinkContractEvidence の入力欄。
文言の正本は @messages/contract/link-contract-evidence/@ の JSON 定義。
-}
module Interface.Catalog.Contract.LinkContractEvidence
    ( linkContractEvidenceTitle
    , linkContractEvidenceFieldLabel
    , linkContractEvidenceDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.LinkContractEvidence (LinkContractEvidenceField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/link-contract-evidence"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


linkContractEvidenceTitle :: Language -> Text
linkContractEvidenceTitle lang = title (localeOf lang)


linkContractEvidenceFieldLabel :: Language -> LinkContractEvidenceField -> Text
linkContractEvidenceFieldLabel lang = \case
    LinkContractEvidenceContract -> fieldLinkContractEvidenceContract (localeOf lang)
    LinkContractEvidenceEvidence -> fieldLinkContractEvidenceEvidence (localeOf lang)
    LinkContractEvidenceReason -> fieldLinkContractEvidenceReason (localeOf lang)


linkContractEvidenceDoneText :: Language -> Text -> Text
linkContractEvidenceDoneText lang = done (localeOf lang)
