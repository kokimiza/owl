{-# LANGUAGE TemplateHaskell #-}

{- | 文言：定期取引（@owl recurring@、設計書 6.24.3）。
文言の正本は @messages/management/recurring/@ の JSON 定義。引数は文言の中の名前の順（アルファベット順）。
-}
module Interface.Catalog.Management.Recurring
    ( showTitle
    , showEmpty
    , showPending
    , showNothingPending
    , showDraftHint
    , showRegistered
    , showColDue
    , showColId
    , showColDescription
    , showColAmount
    , showColStatus
    , showColEntry
    , showColEvidence
    , showColSchedule
    , showColNext
    , showColLast
    , showColNumber
    , showColAccount
    , showColDebit
    , showColCredit
    , showColFrom
    , showColReason
    , showColRecorded
    , showUnprocessed
    , showDrafted
    , showConfirmed
    , showUpcoming
    , showEvidenceMissing
    , showEvidenceWaived
    , showNoValue
    , showVaries
    , showMonthlyOn
    , showMonthlyEnd
    , showYearlyOn
    , showYearlyEnd
    , showHeading
    , showSchedule
    , showNoEnd
    , showForContract
    , showStopped
    , showRecorded
    , showTemplate
    , showAmounts
    , showOccurrences
    , showOlder
    , showNote
    , showMore
    , showTabContext
    , showDetailSchedule
    , showDetailVaries
    , showDraftMade
    , showWithoutAmount
    , lineAmountText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/recurring"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 明細の番号と金額。コマンドの引数と同じ形で示す。
lineAmountText :: Int -> Integer -> Text
lineAmountText n amount = T.show n <> "=" <> groupDigits amount


showTitle :: Language -> Text -> Text
showTitle = title . localeOf


showEmpty :: Language -> Text
showEmpty = empty . localeOf


showPending :: Language -> Int -> Text
showPending = pending . localeOf


showNothingPending :: Language -> Text
showNothingPending = nothingPending . localeOf


showDraftHint :: Language -> Text
showDraftHint = draftHint . localeOf


showRegistered :: Language -> Text
showRegistered = registered . localeOf


showColDue :: Language -> Text
showColDue = colDue . localeOf


showColId :: Language -> Text
showColId = colId . localeOf


showColDescription :: Language -> Text
showColDescription = colDescription . localeOf


showColAmount :: Language -> Text
showColAmount = colAmount . localeOf


showColStatus :: Language -> Text
showColStatus = colStatus . localeOf


showColEntry :: Language -> Text
showColEntry = colEntry . localeOf


showColEvidence :: Language -> Text
showColEvidence = colEvidence . localeOf


showColSchedule :: Language -> Text
showColSchedule = colSchedule . localeOf


showColNext :: Language -> Text
showColNext = colNext . localeOf


showColLast :: Language -> Text
showColLast = colLast . localeOf


showColNumber :: Language -> Text
showColNumber = colNumber . localeOf


showColAccount :: Language -> Text
showColAccount = colAccount . localeOf


showColDebit :: Language -> Text
showColDebit = colDebit . localeOf


showColCredit :: Language -> Text
showColCredit = colCredit . localeOf


showColFrom :: Language -> Text
showColFrom = colFrom . localeOf


showColReason :: Language -> Text
showColReason = colReason . localeOf


showColRecorded :: Language -> Text
showColRecorded = colRecorded . localeOf


showUnprocessed :: Language -> Text
showUnprocessed = unprocessed . localeOf


showDrafted :: Language -> Text
showDrafted = drafted . localeOf


showConfirmed :: Language -> Text
showConfirmed = confirmed . localeOf


showUpcoming :: Language -> Text
showUpcoming = upcoming . localeOf


showEvidenceMissing :: Language -> Text
showEvidenceMissing = evidenceMissing . localeOf


showEvidenceWaived :: Language -> Text -> Text
showEvidenceWaived = evidenceWaived . localeOf


showNoValue :: Language -> Text
showNoValue = noValue . localeOf


showVaries :: Language -> Text
showVaries = varies . localeOf


showMonthlyOn :: Language -> Int -> Text
showMonthlyOn = monthlyOn . localeOf


showMonthlyEnd :: Language -> Text
showMonthlyEnd = monthlyEnd . localeOf


showYearlyOn :: Language -> Int -> Int -> Text
showYearlyOn = yearlyOn . localeOf


showYearlyEnd :: Language -> Int -> Text
showYearlyEnd = yearlyEnd . localeOf


showHeading :: Language -> Text -> Text -> Text
showHeading = heading . localeOf


showSchedule :: Language -> Text -> Text -> Text -> Text
showSchedule = schedule . localeOf


showForContract :: Language -> Text -> Text -> Text
showForContract = forContract . localeOf


showNoEnd :: Language -> Text
showNoEnd = noEnd . localeOf


showStopped :: Language -> Text -> Text -> Text -> Text
showStopped = stopped . localeOf


showRecorded :: Language -> Text -> Text
showRecorded = recorded . localeOf


showTemplate :: Language -> Text -> Text
showTemplate = template . localeOf


showAmounts :: Language -> Text
showAmounts = amounts . localeOf


showOccurrences :: Language -> Text
showOccurrences = occurrences . localeOf


showOlder :: Language -> Int -> Text
showOlder = older . localeOf


showNote :: Language -> Text
showNote = note . localeOf


showWithoutAmount :: Language -> Text -> Text -> Text
showWithoutAmount = withoutAmount . localeOf


showMore :: Language -> Int -> Text
showMore = more . localeOf


showTabContext :: Language -> Text -> Text
showTabContext = tabContext . localeOf


showDetailSchedule :: Language -> Text -> Text -> Text
showDetailSchedule = detailSchedule . localeOf


showDetailVaries :: Language -> Text
showDetailVaries = detailVaries . localeOf


showDraftMade :: Language -> Text -> Text -> Text
showDraftMade = draftMade . localeOf
