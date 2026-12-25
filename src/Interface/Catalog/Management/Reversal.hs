{-# LANGUAGE TemplateHaskell #-}

{- | 文言：期首の取崩し（@owl reversal@、設計書 6.24.4）。
文言の正本は @messages/management/reversal/@ の JSON 定義。
-}
module Interface.Catalog.Management.Reversal
    ( sayTitle
    , sayEmpty
    , sayPending
    , sayNothingPending
    , sayDraftHint
    , sayLeftoverHint
    , sayOthers
    , sayColOn
    , sayColEntry
    , sayColDescription
    , sayColAmount
    , sayColStatus
    , sayColReversing
    , sayColReason
    , sayDue
    , sayDrafted
    , sayConfirmed
    , sayUpcoming
    , sayWithdrawn
    , sayNoValue
    , sayNote
    , sayPeriodNotOpen
    , sayTabContext
    , sayDraftMade
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/management/reversal"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


sayTitle :: Language -> Text -> Text
sayTitle = title . localeOf


sayEmpty :: Language -> Text
sayEmpty = empty . localeOf


sayPending :: Language -> Int -> Text
sayPending = pending . localeOf


sayNothingPending :: Language -> Text
sayNothingPending = nothingPending . localeOf


sayDraftHint :: Language -> Text
sayDraftHint = draftHint . localeOf


sayLeftoverHint :: Language -> Text
sayLeftoverHint = leftoverHint . localeOf


sayOthers :: Language -> Text
sayOthers = others . localeOf


sayColOn :: Language -> Text
sayColOn = colOn . localeOf


sayColEntry :: Language -> Text
sayColEntry = colEntry . localeOf


sayColDescription :: Language -> Text
sayColDescription = colDescription . localeOf


sayColAmount :: Language -> Text
sayColAmount = colAmount . localeOf


sayColStatus :: Language -> Text
sayColStatus = colStatus . localeOf


sayColReversing :: Language -> Text
sayColReversing = colReversing . localeOf


sayColReason :: Language -> Text
sayColReason = colReason . localeOf


sayDue :: Language -> Text
sayDue = due . localeOf


sayDrafted :: Language -> Text
sayDrafted = drafted . localeOf


sayConfirmed :: Language -> Text
sayConfirmed = confirmed . localeOf


sayUpcoming :: Language -> Text
sayUpcoming = upcoming . localeOf


sayWithdrawn :: Language -> Text
sayWithdrawn = withdrawn . localeOf


sayNoValue :: Language -> Text
sayNoValue = noValue . localeOf


sayNote :: Language -> Text
sayNote = note . localeOf


sayPeriodNotOpen :: Language -> Text -> Text -> Text
sayPeriodNotOpen = periodNotOpen . localeOf


sayTabContext :: Language -> Text -> Text
sayTabContext = tabContext . localeOf


sayDraftMade :: Language -> Text -> Text -> Text
sayDraftMade = draftMade . localeOf
