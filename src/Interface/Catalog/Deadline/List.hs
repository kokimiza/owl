{-# LANGUAGE TemplateHaskell #-}

{- | 文言：期限の一覧（設計書 6.27）。
文言の正本は @messages/deadline/list/@ の JSON 定義。
-}
module Interface.Catalog.Deadline.List
    ( amountText
    , basisContractText
    , basisRuleText
    , categoryContractNoticeText
    , categoryContractPaymentText
    , categoryNotificationText
    , categoryOtherText
    , categoryTaxFilingText
    , categoryTaxPaymentText
    , detailText
    , emptyText
    , headingText
    , lineText
    , missingRulesText
    , noTaxpayerText
    , notInBusinessText
    , noteText
    , originalText
    , reviewCheckedText
    , reviewDraftText
    , stateCompletedText
    , stateOverdueText
    , statePendingText
    , uncertainText
    , categoryRepaymentText
    , categoryCollectionText
    , basisScheduleText
    , paidByMatchingText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/deadline/list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


amountText :: Language -> Text -> Text
amountText lang p0 = amount (localeOf lang) p0


basisContractText :: Language -> Text
basisContractText lang = basisContract (localeOf lang)


basisRuleText :: Language -> Text -> Int -> Text -> Text
basisRuleText lang provision version review =
    basisRule (localeOf lang) provision review version


categoryContractNoticeText :: Language -> Text
categoryContractNoticeText lang = categoryContractNotice (localeOf lang)


categoryContractPaymentText :: Language -> Text
categoryContractPaymentText lang = categoryContractPayment (localeOf lang)


categoryNotificationText :: Language -> Text
categoryNotificationText lang = categoryNotification (localeOf lang)


categoryTaxFilingText :: Language -> Text
categoryTaxFilingText lang = categoryTaxFiling (localeOf lang)


categoryTaxPaymentText :: Language -> Text
categoryTaxPaymentText lang = categoryTaxPayment (localeOf lang)


detailText :: Language -> Text -> Text -> Text -> Text -> Text -> Text
detailText lang basisValue noteValue amountValue originalValue uncertainValue =
    detail (localeOf lang) amountValue basisValue noteValue originalValue uncertainValue


emptyText :: Language -> Text
emptyText lang = empty (localeOf lang)


headingText :: Language -> Text -> Text -> Int -> Text
headingText lang from to count = heading (localeOf lang) count from to


lineText :: Language -> Text -> Text -> Text -> Text -> Text -> Text
lineText lang due title category state key =
    line (localeOf lang) category due key state title


missingRulesText :: Language -> Text -> Text
missingRulesText lang p0 = missingRules (localeOf lang) p0


noTaxpayerText :: Language -> Text
noTaxpayerText lang = noTaxpayer (localeOf lang)


notInBusinessText :: Language -> Text -> Text
notInBusinessText lang period = notInBusiness (localeOf lang) period


noteText :: Language -> Text -> Text
noteText lang p0 = note (localeOf lang) p0


originalText :: Language -> Text -> Text
originalText lang p0 = original (localeOf lang) p0


reviewCheckedText :: Language -> Text
reviewCheckedText lang = reviewChecked (localeOf lang)


reviewDraftText :: Language -> Text
reviewDraftText lang = reviewDraft (localeOf lang)


stateCompletedText :: Language -> Text -> Text
stateCompletedText lang p0 = stateCompleted (localeOf lang) p0


stateOverdueText :: Language -> Text
stateOverdueText lang = stateOverdue (localeOf lang)


statePendingText :: Language -> Text
statePendingText lang = statePending (localeOf lang)


uncertainText :: Language -> Text
uncertainText lang = uncertain (localeOf lang)


categoryOtherText :: Language -> Text
categoryOtherText lang = categoryOther (localeOf lang)


categoryRepaymentText :: Language -> Text
categoryRepaymentText lang = categoryRepayment (localeOf lang)


categoryCollectionText :: Language -> Text
categoryCollectionText lang = categoryCollection (localeOf lang)


basisScheduleText :: Language -> Text -> Text
basisScheduleText lang shown = basisSchedule (localeOf lang) shown


paidByMatchingText :: Language -> Text
paidByMatchingText lang = paidByMatching (localeOf lang)
