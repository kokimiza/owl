{-# LANGUAGE TemplateHaskell #-}

{- | 文言：契約台帳の一覧（設計書 6.26）。
文言の正本は @messages/contract/list/@ の JSON 定義。
-}
module Interface.Catalog.Contract.List
    ( cycleMonthlyText
    , cycleMonthsText
    , detailText
    , emptyText
    , evidenceCountText
    , headingText
    , kindInsuranceText
    , kindLeaseText
    , kindLoanText
    , kindOtherText
    , kindServiceText
    , kindSubscriptionText
    , lineText
    , noCounterpartyText
    , noteText
    , noticeText
    , noticeNoneText
    , openEndedText
    , paymentText
    , paymentNoneText
    , paymentShortText
    , periodText
    , renewalAutoText
    , renewalManualText
    , renewalNoneText
    , stateActiveText
    , stateExpiredText
    , stateNotStartedText
    , stateTerminatedText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


cycleMonthlyText :: Language -> Text
cycleMonthlyText lang = cycleMonthly (localeOf lang)


cycleMonthsText :: Language -> Int -> Text
cycleMonthsText lang p0 = cycleMonths (localeOf lang) p0


detailText :: Language -> Text -> Text -> Text -> Text -> Text -> Text
detailText lang renewalValue noticeValue paymentValue evidenceValue noteValue =
    detail (localeOf lang) evidenceValue noteValue noticeValue paymentValue renewalValue


emptyText :: Language -> Text
emptyText lang = empty (localeOf lang)


evidenceCountText :: Language -> Int -> Text
evidenceCountText lang p0 = evidenceCount (localeOf lang) p0


headingText :: Language -> Int -> Text
headingText lang p0 = heading (localeOf lang) p0


kindInsuranceText :: Language -> Text
kindInsuranceText lang = kindInsurance (localeOf lang)


kindLeaseText :: Language -> Text
kindLeaseText lang = kindLease (localeOf lang)


kindLoanText :: Language -> Text
kindLoanText lang = kindLoan (localeOf lang)


kindOtherText :: Language -> Text
kindOtherText lang = kindOther (localeOf lang)


kindServiceText :: Language -> Text
kindServiceText lang = kindService (localeOf lang)


kindSubscriptionText :: Language -> Text
kindSubscriptionText lang = kindSubscription (localeOf lang)


lineText :: Language -> Text -> Text -> Text -> Text -> Text -> Text -> Text
lineText lang ident title kind counterparty periodValue state =
    line (localeOf lang) counterparty ident kind periodValue state title


noCounterpartyText :: Language -> Text
noCounterpartyText lang = noCounterparty (localeOf lang)


noteText :: Language -> Text -> Text
noteText lang p0 = note (localeOf lang) p0


noticeText :: Language -> Text -> Int -> Text
noticeText lang p0 p1 = notice (localeOf lang) p0 p1


noticeNoneText :: Language -> Text
noticeNoneText lang = noticeNone (localeOf lang)


openEndedText :: Language -> Text -> Text
openEndedText lang p0 = openEnded (localeOf lang) p0


paymentText :: Language -> Text -> Text -> Text -> Text
paymentText lang p0 p1 p2 = payment (localeOf lang) p0 p1 p2


paymentNoneText :: Language -> Text
paymentNoneText lang = paymentNone (localeOf lang)


periodText :: Language -> Text -> Text -> Text
periodText lang p0 p1 = period (localeOf lang) p0 p1


renewalAutoText :: Language -> Int -> Text
renewalAutoText lang p0 = renewalAuto (localeOf lang) p0


renewalManualText :: Language -> Text
renewalManualText lang = renewalManual (localeOf lang)


renewalNoneText :: Language -> Text
renewalNoneText lang = renewalNone (localeOf lang)


stateActiveText :: Language -> Text
stateActiveText lang = stateActive (localeOf lang)


stateExpiredText :: Language -> Text
stateExpiredText lang = stateExpired (localeOf lang)


stateNotStartedText :: Language -> Text
stateNotStartedText lang = stateNotStarted (localeOf lang)


stateTerminatedText :: Language -> Text -> Text
stateTerminatedText lang p0 = stateTerminated (localeOf lang) p0


paymentShortText :: Language -> Text -> Text -> Text
paymentShortText lang amount months = paymentShort (localeOf lang) amount months
