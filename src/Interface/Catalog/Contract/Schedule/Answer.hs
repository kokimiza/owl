{-# LANGUAGE TemplateHaskell #-}

-- | 文言：次の期日・残り・過ぎた回・注意（正本は @messages/contract/schedule/answer/@）。
module Interface.Catalog.Contract.Schedule.Answer
    ( sayNextReceived
    , sayNextPaid
    , sayBalanceNow
    , sayEndsOn
    , sayWarnFinal
    , sayWarnEarly
    , sayPastCount
    , sayLaterCount
    , sayMoreHint
    , sayReasonHint
    , sayNoPayment
    , dayText
    , sayBrokenTerms
    , sayPastSummary
    , sayStatusCount
    , sayAccruedNow
    , sayUnexpiredNow
    , sayWarnLeftBehind
    , sayWarnDiffer
    , sayWarnNewSchedule
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day, DayOfWeek (..))
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T
import Data.Time.Calendar qualified as Calendar

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/answer"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 引数：amount・day・interest・principal
sayNextReceived :: Language -> Text -> Text -> Text -> Text -> Text
sayNextReceived lang p0 p1 p2 p3 = nextReceived (localeOf lang) p0 p1 p2 p3


-- | 引数：amount・day・interest・principal
sayNextPaid :: Language -> Text -> Text -> Text -> Text -> Text
sayNextPaid lang p0 p1 p2 p3 = nextPaid (localeOf lang) p0 p1 p2 p3


-- | 引数：balance・beyond・day・within
sayBalanceNow :: Language -> Text -> Text -> Text -> Text -> Text
sayBalanceNow lang p0 p1 p2 p3 = balanceNow (localeOf lang) p0 p1 p2 p3


-- | 引数：count・day
sayEndsOn :: Language -> Int -> Text -> Text
sayEndsOn lang p0 p1 = endsOn (localeOf lang) p0 p1


-- | 引数：amount・before
sayWarnFinal :: Language -> Text -> Text -> Text
sayWarnFinal lang p0 p1 = warnFinal (localeOf lang) p0 p1


-- | 引数：agreed・planned
sayWarnEarly :: Language -> Int -> Int -> Text
sayWarnEarly lang p0 p1 = warnEarly (localeOf lang) p0 p1


sayPastCount :: Language -> Int -> Text
sayPastCount lang p0 = pastCount (localeOf lang) p0


sayLaterCount :: Language -> Int -> Text
sayLaterCount lang p0 = laterCount (localeOf lang) p0


sayMoreHint :: Language -> Text -> Text
sayMoreHint lang p0 = moreHint (localeOf lang) p0


sayReasonHint :: Language -> Text -> Text
sayReasonHint lang p0 = reasonHint (localeOf lang) p0


sayNoPayment :: Language -> Text -> Text
sayNoPayment lang p0 = noPayment (localeOf lang) p0


-- | 日付と曜日。
dayText :: Language -> Day -> Text
dayText lang day = dayOfWeek locale (T.show day) (name locale)
    where
        locale = localeOf lang
        name = case Calendar.dayOfWeek day of
            Monday -> weekday1
            Tuesday -> weekday2
            Wednesday -> weekday3
            Thursday -> weekday4
            Friday -> weekday5
            Saturday -> weekday6
            Sunday -> weekday7


sayBrokenTerms :: Language -> Text
sayBrokenTerms lang = brokenTerms (localeOf lang)


-- | 引数：amount・count・parts
sayPastSummary :: Language -> Text -> Int -> Text -> Text
sayPastSummary lang p0 p1 p2 = pastSummary (localeOf lang) p0 p1 p2


-- | 引数：n・status
sayStatusCount :: Language -> Int -> Text -> Text
sayStatusCount lang p0 p1 = statusCount (localeOf lang) p0 p1


-- | 引数：amount・day
sayAccruedNow :: Language -> Text -> Text -> Text
sayAccruedNow lang p0 p1 = accruedNow (localeOf lang) p0 p1


-- | 引数：amount・day
sayUnexpiredNow :: Language -> Text -> Text -> Text
sayUnexpiredNow lang p0 p1 = unexpiredNow (localeOf lang) p0 p1


sayWarnLeftBehind :: Language -> Int -> Text
sayWarnLeftBehind lang p0 = warnLeftBehind (localeOf lang) p0


sayWarnDiffer :: Language -> Int -> Text
sayWarnDiffer = warnDiffer . localeOf


sayWarnNewSchedule :: Language -> Int -> Text
sayWarnNewSchedule = warnNewSchedule . localeOf
