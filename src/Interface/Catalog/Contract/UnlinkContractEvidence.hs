{-# LANGUAGE TemplateHaskell #-}

{- | 文言：UnlinkContractEvidence の入力欄。
文言の正本は @messages/contract/unlink-contract-evidence/@ の JSON 定義。
-}
module Interface.Catalog.Contract.UnlinkContractEvidence
    ( unlinkContractEvidenceTitle
    , unlinkContractEvidenceFieldLabel
    , unlinkContractEvidenceDoneText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Contract.UnlinkContractEvidence (UnlinkContractEvidenceField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/unlink-contract-evidence"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


unlinkContractEvidenceTitle :: Language -> Text
unlinkContractEvidenceTitle lang = title (localeOf lang)


unlinkContractEvidenceFieldLabel :: Language -> UnlinkContractEvidenceField -> Text
unlinkContractEvidenceFieldLabel lang = \case
    UnlinkContractEvidenceContract -> fieldUnlinkContractEvidenceContract (localeOf lang)
    UnlinkContractEvidenceEvidence -> fieldUnlinkContractEvidenceEvidence (localeOf lang)
    UnlinkContractEvidenceReason -> fieldUnlinkContractEvidenceReason (localeOf lang)


unlinkContractEvidenceDoneText :: Language -> Text -> Text
unlinkContractEvidenceDoneText lang = done (localeOf lang)
