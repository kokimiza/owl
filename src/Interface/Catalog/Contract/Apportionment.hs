{-# LANGUAGE TemplateHaskell #-}

{- | 文言：前払・前受の期間配分（設計書 6.34.5）。
文言の正本は @messages/contract/apportionment/@ の JSON 定義。引数は文言の中の名前の順（アルファベット順）。
-}
module Interface.Catalog.Contract.Apportionment
    ( tellListHeading
    , tellEmpty
    , tellColContract
    , tellColTitle
    , tellColCounterparty
    , tellColNumber
    , tellColSide
    , tellColFrom
    , tellColTo
    , tellColTotal
    , tellColAllocated
    , tellColUnexpired
    , tellColDay
    , tellColShare
    , tellColExact
    , tellPrepaid
    , tellReceived
    , tellTitle
    , tellCounterparty
    , tellNoValue
    , tellTerms
    , tellMethod
    , tellByDay
    , tellByMonth
    , tellByMonthCounted
    , tellByMonthSkipped
    , tellRecordedIn
    , tellNotRecorded
    , tellAllocated
    , tellUnexpired
    , tellWithinYear
    , tellEnded
    , tellResidual
    , tellRetracted
    , tellTotals
    , tellSeveral
    , tellNotFound
    , tellCandidates
    , tellCandidate
    , tellNote
    , tellRetractedNote
    , tellRecorded
    , tellEndRecorded
    , tellRetractRecorded
    , apportionmentDocumentKind
    , shareText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/apportionment"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


-- | 書き出す文書の種類。言語によらない。
apportionmentDocumentKind :: Text
apportionmentDocumentKind = "apportionment-schedule"


-- | 経過した数と全体の数（日数か月数）。
shareText :: Integer -> Integer -> Text
shareText elapsed whole = T.show elapsed <> "/" <> T.show whole


tellListHeading :: Language -> Text -> Text
tellListHeading = listHeading . localeOf


tellEmpty :: Language -> Text
tellEmpty = empty . localeOf


tellColContract :: Language -> Text
tellColContract = colContract . localeOf


tellColTitle :: Language -> Text
tellColTitle = colTitle . localeOf


tellColCounterparty :: Language -> Text
tellColCounterparty = colCounterparty . localeOf


tellColNumber :: Language -> Text
tellColNumber = colNumber . localeOf


tellColSide :: Language -> Text
tellColSide = colSide . localeOf


tellColFrom :: Language -> Text
tellColFrom = colFrom . localeOf


tellColTo :: Language -> Text
tellColTo = colTo . localeOf


tellColTotal :: Language -> Text
tellColTotal = colTotal . localeOf


tellColAllocated :: Language -> Text
tellColAllocated = colAllocated . localeOf


tellColUnexpired :: Language -> Text
tellColUnexpired = colUnexpired . localeOf


tellColDay :: Language -> Text
tellColDay = colDay . localeOf


tellColShare :: Language -> Text
tellColShare = colShare . localeOf


tellColExact :: Language -> Text
tellColExact = colExact . localeOf


tellPrepaid :: Language -> Text
tellPrepaid = prepaid . localeOf


tellReceived :: Language -> Text
tellReceived = received . localeOf


tellTitle :: Language -> Text -> Text -> Text -> Text
tellTitle = title . localeOf


tellCounterparty :: Language -> Text -> Text
tellCounterparty = counterparty . localeOf


tellNoValue :: Language -> Text
tellNoValue = noValue . localeOf


tellTerms :: Language -> Text -> Text -> Text -> Text -> Text
tellTerms = terms . localeOf


tellMethod :: Language -> Text -> Text -> Text
tellMethod = method . localeOf


tellByDay :: Language -> Text
tellByDay = byDay . localeOf


tellByMonth :: Language -> Text
tellByMonth = byMonth . localeOf


tellByMonthCounted :: Language -> Text
tellByMonthCounted = byMonthCounted . localeOf


tellByMonthSkipped :: Language -> Text
tellByMonthSkipped = byMonthSkipped . localeOf


tellRecordedIn :: Language -> Text -> Text
tellRecordedIn = recordedIn . localeOf


tellNotRecorded :: Language -> Text
tellNotRecorded = notRecorded . localeOf


tellAllocated :: Language -> Text -> Text -> Text
tellAllocated = allocated . localeOf


tellUnexpired :: Language -> Text -> Text
tellUnexpired = unexpired . localeOf


tellWithinYear :: Language -> Text -> Text -> Text
tellWithinYear = withinYear . localeOf


tellEnded :: Language -> Text -> Text -> Text -> Text
tellEnded = ended . localeOf


tellResidual :: Language -> Text -> Text -> Text -> Text
tellResidual = residual . localeOf


tellRetracted :: Language -> Text -> Text -> Text
tellRetracted = retracted . localeOf


tellTotals :: Language -> Text -> Text -> Text -> Text -> Text
tellTotals = totals . localeOf


tellSeveral :: Language -> Text -> Text
tellSeveral = several . localeOf


tellNotFound :: Language -> Text -> Text
tellNotFound = notFound . localeOf


tellCandidates :: Language -> Text -> Text
tellCandidates = candidates . localeOf


tellCandidate :: Language -> Text -> Text -> Text
tellCandidate = candidate . localeOf


tellNote :: Language -> Text
tellNote = note . localeOf


tellRetractedNote :: Language -> Text -> Text
tellRetractedNote = retractedNote . localeOf


tellRecorded :: Language -> Text -> Text -> Text
tellRecorded = recorded . localeOf


tellEndRecorded :: Language -> Text -> Text -> Text
tellEndRecorded = endRecorded . localeOf


tellRetractRecorded :: Language -> Text -> Text -> Text
tellRetractRecorded = retractRecorded . localeOf
