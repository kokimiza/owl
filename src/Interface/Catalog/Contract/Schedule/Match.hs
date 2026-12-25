{-# LANGUAGE TemplateHaskell #-}

-- | 文言：回の状態と、対応付けた仕訳・根拠（正本は @messages/contract/schedule/match/@）。
module Interface.Catalog.Contract.Schedule.Match
    ( sayStatusPlanned
    , sayStatusNotMatched
    , sayStatusAwaits
    , sayStatusPartly
    , sayStatusPaid
    , sayStatusReview
    , sayStateLine
    , sayStillToPay
    , sayBeyondPlan
    , sayMatchCounts
    , sayMatchAwaits
    , sayMatchLapsed
    , sayMatchUnsupported
    , sayPartOf
    , sayPurposeFees
    , sayPurposeInterest
    , sayPurposePrincipal
    , sayBasisContract
    , sayBasisAgreed
    , sayBasisLaw
    , sayNoEntryMatched
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/match"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayStatusPlanned :: Language -> Text
sayStatusPlanned lang = statusPlanned (localeOf lang)


sayStatusNotMatched :: Language -> Text
sayStatusNotMatched lang = statusNotMatched (localeOf lang)


sayStatusAwaits :: Language -> Text
sayStatusAwaits lang = statusAwaits (localeOf lang)


sayStatusPartly :: Language -> Text
sayStatusPartly lang = statusPartly (localeOf lang)


sayStatusPaid :: Language -> Text
sayStatusPaid lang = statusPaid (localeOf lang)


sayStatusReview :: Language -> Text
sayStatusReview lang = statusReview (localeOf lang)


sayStateLine :: Language -> Text -> Text
sayStateLine lang p0 = stateLine (localeOf lang) p0


-- | 引数：interest・principal
sayStillToPay :: Language -> Text -> Text -> Text
sayStillToPay lang p0 p1 = stillToPay (localeOf lang) p0 p1


-- | 引数：amount・purpose
sayBeyondPlan :: Language -> Text -> Text -> Text
sayBeyondPlan lang p0 p1 = beyondPlan (localeOf lang) p0 p1


-- | 引数：basis・day・entry・parts・tx
sayMatchCounts :: Language -> Text -> Text -> Text -> Text -> Text -> Text
sayMatchCounts lang p0 p1 p2 p3 p4 = matchCounts (localeOf lang) p0 p1 p2 p3 p4


-- | 引数：basis・day・entry・parts・tx
sayMatchAwaits :: Language -> Text -> Text -> Text -> Text -> Text -> Text
sayMatchAwaits lang p0 p1 p2 p3 p4 = matchAwaits (localeOf lang) p0 p1 p2 p3 p4


-- | 引数：entry・tx
sayMatchLapsed :: Language -> Text -> Text -> Text
sayMatchLapsed lang p0 p1 = matchLapsed (localeOf lang) p0 p1


-- | 引数：entry・tx
sayMatchUnsupported :: Language -> Text -> Text -> Text
sayMatchUnsupported lang p0 p1 = matchUnsupported (localeOf lang) p0 p1


-- | 引数：amount・purpose
sayPartOf :: Language -> Text -> Text -> Text
sayPartOf lang p0 p1 = partOf (localeOf lang) p0 p1


sayPurposeFees :: Language -> Text
sayPurposeFees lang = purposeFees (localeOf lang)


sayPurposeInterest :: Language -> Text
sayPurposeInterest lang = purposeInterest (localeOf lang)


sayPurposePrincipal :: Language -> Text
sayPurposePrincipal lang = purposePrincipal (localeOf lang)


sayBasisContract :: Language -> Text
sayBasisContract lang = basisContract (localeOf lang)


sayBasisAgreed :: Language -> Text -> Text
sayBasisAgreed lang p0 = basisAgreed (localeOf lang) p0


sayBasisLaw :: Language -> Text -> Text
sayBasisLaw lang p0 = basisLaw (localeOf lang) p0


sayNoEntryMatched :: Language -> Text
sayNoEntryMatched lang = noEntryMatched (localeOf lang)
