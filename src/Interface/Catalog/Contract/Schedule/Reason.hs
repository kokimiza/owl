{-# LANGUAGE TemplateHaskell #-}

-- | 文言：一回の利息の計算と、前の回との差（正本は @messages/contract/schedule/reason/@）。
module Interface.Catalog.Contract.Schedule.Reason
    ( sayInstallment
    , sayOpeningInterest
    , sayPrepaymentLine
    , saySegment
    , sayMonths
    , sayDays
    , sayBracketed
    , sayBasis
    , sayNoInterest
    , sayUncertainMark
    , sayReasonTitle
    , sayLineNumber
    , sayComputed
    , sayDiffMore
    , sayDiffLess
    , sayDiffSame
    , sayDiffPrincipal
    , sayDiffRate
    , sayDiffDays
    , sayPeriodDays
    , sayPeriodMonths
    , sayRateByTerms
    , sayRateByChange
    , sayWithinPeriod
    , sayStatedReason
    , sayComputedReason
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/reason"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayInstallment :: Language -> Int -> Text
sayInstallment lang p0 = installment (localeOf lang) p0


sayOpeningInterest :: Language -> Text
sayOpeningInterest lang = openingInterest (localeOf lang)


sayPrepaymentLine :: Language -> Text
sayPrepaymentLine lang = prepaymentLine (localeOf lang)


-- | 引数：amount・length・rate
saySegment :: Language -> Text -> Text -> Text -> Text
saySegment lang p0 p1 p2 = segment (localeOf lang) p0 p1 p2


sayMonths :: Language -> Int -> Text
sayMonths lang p0 = months (localeOf lang) p0


-- | 引数：n・year
sayDays :: Language -> Text -> Int -> Text
sayDays lang p0 p1 = days (localeOf lang) p0 p1


sayBracketed :: Language -> Text -> Text
sayBracketed lang p0 = bracketed (localeOf lang) p0


-- | 引数：exact・parts・rounding
sayBasis :: Language -> Text -> Text -> Text -> Text
sayBasis lang p0 p1 p2 = basis (localeOf lang) p0 p1 p2


sayNoInterest :: Language -> Text
sayNoInterest lang = noInterest (localeOf lang)


sayUncertainMark :: Language -> Text -> Text
sayUncertainMark lang p0 = uncertainMark (localeOf lang) p0


-- | 引数：day・interest・line
sayReasonTitle :: Language -> Text -> Text -> Text -> Text
sayReasonTitle lang p0 p1 p2 = reasonTitle (localeOf lang) p0 p1 p2


sayLineNumber :: Language -> Int -> Text
sayLineNumber lang p0 = lineNumber (localeOf lang) p0


sayComputed :: Language -> Text -> Text
sayComputed lang p0 = computed (localeOf lang) p0


-- | 引数：amount・reasons
sayDiffMore :: Language -> Text -> Text -> Text
sayDiffMore lang p0 p1 = diffMore (localeOf lang) p0 p1


-- | 引数：amount・reasons
sayDiffLess :: Language -> Text -> Text -> Text
sayDiffLess lang p0 p1 = diffLess (localeOf lang) p0 p1


sayDiffSame :: Language -> Text
sayDiffSame lang = diffSame (localeOf lang)


-- | 引数：after・before
sayDiffPrincipal :: Language -> Text -> Text -> Text
sayDiffPrincipal lang p0 p1 = diffPrincipal (localeOf lang) p0 p1


-- | 引数：after・before
sayDiffRate :: Language -> Text -> Text -> Text
sayDiffRate lang p0 p1 = diffRate (localeOf lang) p0 p1


-- | 引数：after・before
sayDiffDays :: Language -> Text -> Text -> Text
sayDiffDays lang p0 p1 = diffDays (localeOf lang) p0 p1


sayPeriodDays :: Language -> Text -> Text
sayPeriodDays lang p0 = periodDays (localeOf lang) p0


-- | 引数：days・months
sayPeriodMonths :: Language -> Text -> Int -> Text
sayPeriodMonths lang p0 p1 = periodMonths (localeOf lang) p0 p1


sayRateByTerms :: Language -> Text -> Text
sayRateByTerms lang p0 = rateByTerms (localeOf lang) p0


-- | 引数：day・reason・tx
sayRateByChange :: Language -> Text -> Text -> Text -> Text
sayRateByChange lang p0 p1 p2 = rateByChange (localeOf lang) p0 p1 p2


-- | 引数：first・later
sayWithinPeriod :: Language -> Text -> Text -> Text
sayWithinPeriod lang p0 p1 = withinPeriod (localeOf lang) p0 p1


sayStatedReason :: Language -> Text -> Int -> Text
sayStatedReason = statedReason . localeOf


sayComputedReason :: Language -> Text -> Text -> Text -> Text -> Text
sayComputedReason = computedReason . localeOf
