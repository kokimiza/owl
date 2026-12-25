{-# LANGUAGE TemplateHaskell #-}

-- | 文言：予定の表と書き出しの見出し（正本は @messages/contract/schedule/column/@）。
module Interface.Catalog.Contract.Schedule.Column
    ( sayColContract
    , sayColTitle
    , sayColCounterparty
    , sayColSide
    , sayColNext
    , sayColPrincipal
    , sayColInterest
    , sayColPayment
    , sayColBalance
    , sayColLine
    , sayColDue
    , sayColBasis
    , sayLent
    , sayBorrowed
    , sayColMayMove
    , sayColStatus
    , sayColPaidInterest
    , sayColPaidPrincipal
    , sayColEntries
    , sayColPlainPrincipal
    , sayColPlainInterest
    , sayColPlainBalance
    , sayColComputed
    , sayColDifference
    , sayColBalanceDifference
    , sayColStatedBy
    , sayColPrincipalDifference
    , sayColInterestDifference
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/contract/schedule/column"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayColContract :: Language -> Text
sayColContract lang = colContract (localeOf lang)


sayColTitle :: Language -> Text
sayColTitle lang = colTitle (localeOf lang)


sayColCounterparty :: Language -> Text
sayColCounterparty lang = colCounterparty (localeOf lang)


sayColSide :: Language -> Text
sayColSide lang = colSide (localeOf lang)


sayColNext :: Language -> Text
sayColNext lang = colNext (localeOf lang)


sayColPrincipal :: Language -> Text
sayColPrincipal lang = colPrincipal (localeOf lang)


sayColInterest :: Language -> Text
sayColInterest lang = colInterest (localeOf lang)


sayColPayment :: Language -> Text
sayColPayment lang = colPayment (localeOf lang)


sayColBalance :: Language -> Text
sayColBalance lang = colBalance (localeOf lang)


sayColLine :: Language -> Text
sayColLine lang = colLine (localeOf lang)


sayColDue :: Language -> Text
sayColDue lang = colDue (localeOf lang)


sayColBasis :: Language -> Text
sayColBasis lang = colBasis (localeOf lang)


sayLent :: Language -> Text
sayLent lang = lent (localeOf lang)


sayBorrowed :: Language -> Text
sayBorrowed lang = borrowed (localeOf lang)


sayColMayMove :: Language -> Text
sayColMayMove lang = colMayMove (localeOf lang)


sayColStatus :: Language -> Text
sayColStatus lang = colStatus (localeOf lang)


sayColPaidInterest :: Language -> Text
sayColPaidInterest lang = colPaidInterest (localeOf lang)


sayColPaidPrincipal :: Language -> Text
sayColPaidPrincipal lang = colPaidPrincipal (localeOf lang)


sayColEntries :: Language -> Text
sayColEntries lang = colEntries (localeOf lang)


sayColPlainPrincipal :: Language -> Text
sayColPlainPrincipal lang = colPlainPrincipal (localeOf lang)


sayColPlainInterest :: Language -> Text
sayColPlainInterest lang = colPlainInterest (localeOf lang)


sayColPlainBalance :: Language -> Text
sayColPlainBalance lang = colPlainBalance (localeOf lang)


sayColComputed :: Language -> Text
sayColComputed = colComputed . localeOf


sayColDifference :: Language -> Text
sayColDifference = colDifference . localeOf


sayColBalanceDifference :: Language -> Text
sayColBalanceDifference = colBalanceDifference . localeOf


sayColStatedBy :: Language -> Text
sayColStatedBy = colStatedBy . localeOf


sayColPrincipalDifference :: Language -> Text
sayColPrincipalDifference = colPrincipalDifference . localeOf


sayColInterestDifference :: Language -> Text
sayColInterestDifference = colInterestDifference . localeOf
