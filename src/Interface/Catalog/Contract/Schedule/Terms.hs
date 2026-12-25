{-# LANGUAGE TemplateHaskell #-}

-- | 文言：返済の条件と、その変更（正本は @messages/contract/schedule/terms/@）。
module Interface.Catalog.Contract.Schedule.Terms
    ( sayTitle
    , sayCounterparty
    , sayInception
    , sayCarriedIn
    , sayRate
    , sayRepayment
    , sayLevelPayment
    , sayLevelPrincipal
    , sayBullet
    , sayDues
    , sayDueRule
    , saySameDay
    , sayMonthEnd
    , sayHolidayKeep
    , sayHolidayPrevious
    , sayHolidayNext
    , sayHolidayInMonth
    , sayConvention
    , sayDaily
    , sayMonthly
    , sayOver365
    , sayOverActual
    , sayEndsFirst
    , sayEndsLast
    , sayEndsBoth
    , sayEndsNeither
    , sayCountToMoved
    , sayCountToOriginal
    , sayArrears
    , sayAdvance
    , sayRoundDown
    , sayRoundUp
    , sayRoundHalfUp
    , sayRoundHalfEven
    , sayRecordedIn
    , sayEvidence
    , sayNoEvidence
    , sayChanges
    , sayChangeLine
    , sayChangeRate
    , sayChangeRepayment
    , sayChangeDues
    , sayChangeInterest
    , sayPrepaid
    , sayKeepPayment
    , sayReducePayment
    , sayPayNow
    , sayPayNext
    , sayTriedOnly
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/terms"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数：id・title
sayTitle :: Language -> Text -> Text -> Text
sayTitle lang p0 p1 = title (localeOf lang) p0 p1


sayCounterparty :: Language -> Text -> Text
sayCounterparty lang p0 = counterparty (localeOf lang) p0


-- | 引数：amount・day・side
sayInception :: Language -> Text -> Text -> Text -> Text
sayInception lang p0 p1 p2 = inception (localeOf lang) p0 p1 p2


-- | 引数：amount・day・side
sayCarriedIn :: Language -> Text -> Text -> Text -> Text
sayCarriedIn lang p0 p1 p2 = carriedIn (localeOf lang) p0 p1 p2


sayRate :: Language -> Text -> Text
sayRate lang p0 = rate (localeOf lang) p0


sayRepayment :: Language -> Text -> Text
sayRepayment lang p0 = repayment (localeOf lang) p0


sayLevelPayment :: Language -> Text -> Text
sayLevelPayment lang p0 = levelPayment (localeOf lang) p0


sayLevelPrincipal :: Language -> Text -> Text
sayLevelPrincipal lang p0 = levelPrincipal (localeOf lang) p0


sayBullet :: Language -> Text
sayBullet lang = bullet (localeOf lang)


sayDues :: Language -> Text -> Text
sayDues lang p0 = dues (localeOf lang) p0


-- | 引数：day・first・holiday・months・times
sayDueRule :: Language -> Text -> Text -> Text -> Int -> Int -> Text
sayDueRule lang p0 p1 p2 p3 p4 = dueRule (localeOf lang) p0 p1 p2 p3 p4


saySameDay :: Language -> Text
saySameDay lang = sameDay (localeOf lang)


sayMonthEnd :: Language -> Text
sayMonthEnd lang = monthEnd (localeOf lang)


sayHolidayKeep :: Language -> Text
sayHolidayKeep lang = holidayKeep (localeOf lang)


sayHolidayPrevious :: Language -> Text
sayHolidayPrevious lang = holidayPrevious (localeOf lang)


sayHolidayNext :: Language -> Text
sayHolidayNext lang = holidayNext (localeOf lang)


sayHolidayInMonth :: Language -> Text
sayHolidayInMonth lang = holidayInMonth (localeOf lang)


-- | 引数：count・rounding・timing
sayConvention :: Language -> Text -> Text -> Text -> Text
sayConvention lang p0 p1 p2 = convention (localeOf lang) p0 p1 p2


-- | 引数：basis・ends・moved
sayDaily :: Language -> Text -> Text -> Text -> Text
sayDaily lang p0 p1 p2 = daily (localeOf lang) p0 p1 p2


sayMonthly :: Language -> Text -> Text
sayMonthly lang p0 = monthly (localeOf lang) p0


sayOver365 :: Language -> Text
sayOver365 lang = over365 (localeOf lang)


sayOverActual :: Language -> Text
sayOverActual lang = overActual (localeOf lang)


sayEndsFirst :: Language -> Text
sayEndsFirst lang = endsFirst (localeOf lang)


sayEndsLast :: Language -> Text
sayEndsLast lang = endsLast (localeOf lang)


sayEndsBoth :: Language -> Text
sayEndsBoth lang = endsBoth (localeOf lang)


sayEndsNeither :: Language -> Text
sayEndsNeither lang = endsNeither (localeOf lang)


sayCountToMoved :: Language -> Text
sayCountToMoved lang = countToMoved (localeOf lang)


sayCountToOriginal :: Language -> Text
sayCountToOriginal lang = countToOriginal (localeOf lang)


sayArrears :: Language -> Text
sayArrears lang = arrears (localeOf lang)


sayAdvance :: Language -> Text
sayAdvance lang = advance (localeOf lang)


sayRoundDown :: Language -> Text
sayRoundDown lang = roundDown (localeOf lang)


sayRoundUp :: Language -> Text
sayRoundUp lang = roundUp (localeOf lang)


sayRoundHalfUp :: Language -> Text
sayRoundHalfUp lang = roundHalfUp (localeOf lang)


sayRoundHalfEven :: Language -> Text
sayRoundHalfEven lang = roundHalfEven (localeOf lang)


sayRecordedIn :: Language -> Text -> Text
sayRecordedIn lang p0 = recordedIn (localeOf lang) p0


sayEvidence :: Language -> Text -> Text
sayEvidence lang p0 = evidence (localeOf lang) p0


sayNoEvidence :: Language -> Text
sayNoEvidence lang = noEvidence (localeOf lang)


sayChanges :: Language -> Text
sayChanges lang = changes (localeOf lang)


-- | 引数：change・day・reason・tx
sayChangeLine :: Language -> Text -> Text -> Text -> Text -> Text
sayChangeLine lang p0 p1 p2 p3 = changeLine (localeOf lang) p0 p1 p2 p3


sayChangeRate :: Language -> Text -> Text
sayChangeRate lang p0 = changeRate (localeOf lang) p0


sayChangeRepayment :: Language -> Text -> Text
sayChangeRepayment lang p0 = changeRepayment (localeOf lang) p0


sayChangeDues :: Language -> Text -> Text
sayChangeDues lang p0 = changeDues (localeOf lang) p0


-- | 引数：count・rounding
sayChangeInterest :: Language -> Text -> Text -> Text
sayChangeInterest lang p0 p1 = changeInterest (localeOf lang) p0 p1


-- | 引数：amount・effect・interest
sayPrepaid :: Language -> Text -> Text -> Text -> Text
sayPrepaid lang p0 p1 p2 = prepaid (localeOf lang) p0 p1 p2


sayKeepPayment :: Language -> Text
sayKeepPayment lang = keepPayment (localeOf lang)


sayReducePayment :: Language -> Text -> Text
sayReducePayment lang p0 = reducePayment (localeOf lang) p0


sayPayNow :: Language -> Text
sayPayNow lang = payNow (localeOf lang)


sayPayNext :: Language -> Text
sayPayNext lang = payNext (localeOf lang)


sayTriedOnly :: Language -> Text
sayTriedOnly lang = triedOnly (localeOf lang)
