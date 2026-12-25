{-# LANGUAGE TemplateHaskell #-}

-- | 文言：予定を時の順に示す画面（正本は @messages/contract/schedule/timeline/@）。
module Interface.Catalog.Contract.Schedule.Timeline
    ( sayTimelineHeading
    , sayTimelineNote
    , sayProgressLabel
    , sayProgressValue
    , sayEarlierRow
    , sayYearRow
    , sayChangeRow
    , sayEarlierDetail
    , sayYearDetail
    , sayFoldHint
    , sayRecordTitle
    , sayNoRecord
    , sayNoTerms
    , sayMarkNext
    , sayMarkOpen
    , sayMarkClosed
    , sayMarkPaid
    , sayMarkPartly
    , sayMarkAwaits
    , sayMarkNotMatched
    , sayMarkReview
    , sayYearPrepaidMark
    , sayYearChangedMark
    , sayYearPrepaid
    , sayYearChanged
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/timeline"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayTimelineHeading :: Language -> Text
sayTimelineHeading lang = timelineHeading (localeOf lang)


sayTimelineNote :: Language -> Text
sayTimelineNote lang = timelineNote (localeOf lang)


sayProgressLabel :: Language -> Text
sayProgressLabel lang = progressLabel (localeOf lang)


sayProgressValue :: Language -> Text -> Text
sayProgressValue lang p0 = progressValue (localeOf lang) p0


sayEarlierRow :: Language -> Int -> Text
sayEarlierRow lang p0 = earlierRow (localeOf lang) p0


-- | 引数：count・year
sayYearRow :: Language -> Int -> Text -> Text
sayYearRow lang p0 p1 = yearRow (localeOf lang) p0 p1


-- | 引数：day・reason・what
sayChangeRow :: Language -> Text -> Text -> Text -> Text
sayChangeRow lang p0 p1 p2 = changeRow (localeOf lang) p0 p1 p2


sayEarlierDetail :: Language -> Int -> Text
sayEarlierDetail lang p0 = earlierDetail (localeOf lang) p0


-- | 引数：balance・percent
sayYearDetail :: Language -> Text -> Text -> Text
sayYearDetail lang p0 p1 = yearDetail (localeOf lang) p0 p1


sayFoldHint :: Language -> Text
sayFoldHint lang = foldHint (localeOf lang)


sayRecordTitle :: Language -> Text
sayRecordTitle lang = recordTitle (localeOf lang)


sayNoRecord :: Language -> Text
sayNoRecord lang = noRecord (localeOf lang)


sayNoTerms :: Language -> Text -> Text
sayNoTerms lang p0 = noTerms (localeOf lang) p0


sayMarkNext :: Language -> Text
sayMarkNext lang = markNext (localeOf lang)


sayMarkOpen :: Language -> Text
sayMarkOpen lang = markOpen (localeOf lang)


sayMarkClosed :: Language -> Text
sayMarkClosed lang = markClosed (localeOf lang)


sayMarkPaid :: Language -> Text
sayMarkPaid lang = markPaid (localeOf lang)


sayMarkPartly :: Language -> Text
sayMarkPartly lang = markPartly (localeOf lang)


sayMarkAwaits :: Language -> Text
sayMarkAwaits lang = markAwaits (localeOf lang)


sayMarkNotMatched :: Language -> Text
sayMarkNotMatched lang = markNotMatched (localeOf lang)


sayMarkReview :: Language -> Text
sayMarkReview lang = markReview (localeOf lang)


sayYearPrepaidMark :: Language -> Text
sayYearPrepaidMark lang = yearPrepaidMark (localeOf lang)


sayYearChangedMark :: Language -> Text
sayYearChangedMark lang = yearChangedMark (localeOf lang)


-- | 引数：amount・count
sayYearPrepaid :: Language -> Text -> Int -> Text
sayYearPrepaid lang p0 p1 = yearPrepaid (localeOf lang) p0 p1


sayYearChanged :: Language -> Text -> Text
sayYearChanged lang p0 = yearChanged (localeOf lang) p0
