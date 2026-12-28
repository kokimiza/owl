{-# LANGUAGE TemplateHaskell #-}

{- | 文言：取引情報と仕訳明細表の記録（要件 7.1）。
文言の正本は @messages/transaction/record-transaction/@ の JSON 定義。
-}
module Interface.Catalog.Transaction.RecordTransaction
    ( recordTransactionTitle
    , transactionFieldLabel
    , recordedText
    , confirmTitleText
    , confirmLineText
    , confirmDebitTotalText
    , confirmCreditTotalText
    , confirmDifferenceText
    , confirmTaxTotalText
    , confirmEvidenceText
    , confirmClearingsText
    , confirmPostText
    , confirmDraftText
    , confirmHintText
    , confirmRateUndecidedText
    , confirmInclusiveUnconfirmedText
    , confirmTaxUnconfirmedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/transaction/record-transaction"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


recordTransactionTitle :: Language -> Text
recordTransactionTitle lang = title (localeOf lang)


transactionFieldLabel :: Language -> TransactionField -> Text
transactionFieldLabel lang = \case
    KindField -> fieldKind locale
    DateField -> fieldDate locale
    DescriptionField -> fieldDescription locale
    CounterpartyField -> fieldCounterparty locale
    LinesField -> fieldLines locale
    EvidenceField -> fieldEvidence locale
    ClearingsField -> fieldClearings locale
    TreatmentField -> fieldTreatment locale
    ReasonField -> fieldReason locale
    ManualReasonField -> fieldManualReason locale
    PostField -> fieldPost locale
    where
        locale = localeOf lang


-- | 別々に作られた事実・判断・仕訳の短縮 ID と、仕訳を確定したか（UX-006）。
recordedText :: Language -> Text -> Text -> Text -> Bool -> Text
recordedText lang fact decision entry posted
    | posted = recordedPosted locale decision entry fact
    | otherwise = recordedDraft locale decision entry fact
    where
        locale = localeOf lang


confirmTitleText, confirmPostText, confirmDraftText, confirmHintText :: Language -> Text
confirmTitleText lang = confirmTitle (localeOf lang)
confirmPostText lang = confirmPost (localeOf lang)
confirmDraftText lang = confirmDraft (localeOf lang)
confirmHintText lang = confirmHint (localeOf lang)


confirmRateUndecidedText :: Language -> Text
confirmRateUndecidedText lang = confirmRateUndecided (localeOf lang)


confirmInclusiveUnconfirmedText :: Language -> Text
confirmInclusiveUnconfirmedText = confirmInclusiveUnconfirmed . localeOf


confirmTaxUnconfirmedText :: Language -> Text
confirmTaxUnconfirmedText = confirmTaxUnconfirmed . localeOf


confirmLineText :: Language -> Text -> Text
confirmLineText lang = confirmLine (localeOf lang)


confirmDebitTotalText
    , confirmCreditTotalText
    , confirmDifferenceText
    , confirmTaxTotalText
        :: Language -> Integer -> Text
confirmDebitTotalText lang = confirmDebitTotal (localeOf lang)
confirmCreditTotalText lang = confirmCreditTotal (localeOf lang)
confirmDifferenceText lang = confirmDifference (localeOf lang)
confirmTaxTotalText lang = confirmTaxTotal (localeOf lang)


confirmEvidenceText, confirmClearingsText :: Language -> Text -> Text
confirmEvidenceText lang = confirmEvidence (localeOf lang)
confirmClearingsText lang = confirmClearings (localeOf lang)
