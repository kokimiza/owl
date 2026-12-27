{-# LANGUAGE TemplateHaskell #-}

-- | 文言：競合と解決（設計書 9.11.7）（正本は @messages/cli/sync/conflict/@）。
module Interface.Catalog.Cli.Sync.Conflict
    ( noConflictText
    , mergeableDivergenceText
    , conflictHeadingText
    , branchTipText
    , branchTxText
    , conflictSameRecordsText
    , conflictBookWideText
    , conflictErasureText
    , conflictInvalidText
    , conflictTrialBalanceDiffText
    , conflictTrialBalanceBalanceText
    , conflictTrialBalanceSeparatorText
    , conflictNoTrialBalanceDiffText
    , conflictGuidanceText
    , resolveDoneText
    , resolveNoConflictText
    , resolveMergeableText
    , resolveBadTipText
    , resolveAmbiguousText
    , resolveEmptyReasonText
    , resolveFailedText
    , resolveApprovalRequiredText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sync/conflict"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


noConflictText :: Language -> Text
noConflictText lang = noConflict (localeOf lang)


mergeableDivergenceText :: Language -> Int -> Text
mergeableDivergenceText lang = mergeableDivergence (localeOf lang)


conflictHeadingText :: Language -> Int -> Text
conflictHeadingText lang = conflictHeading (localeOf lang)


branchTipText :: Language -> Text -> Text -> Int -> Text
branchTipText = \lang tip full count -> branchTip (localeOf lang) count full tip


branchTxText :: Language -> Text -> Text -> Text
branchTxText lang tx peer = branchTx (localeOf lang) peer tx


conflictSameRecordsText :: Language -> Text -> Text
conflictSameRecordsText lang = conflictSameRecords (localeOf lang)


conflictErasureText :: Language -> Text -> Text
conflictErasureText lang = conflictErasure (localeOf lang)


conflictBookWideText :: Language -> Text -> Text
conflictBookWideText lang = conflictBookWide (localeOf lang)


conflictInvalidText :: Language -> Text -> Text
conflictInvalidText lang = conflictInvalid (localeOf lang)


conflictTrialBalanceDiffText :: Language -> Text -> Text -> Text
conflictTrialBalanceDiffText lang account balances =
    conflictTrialBalanceDiff (localeOf lang) account balances


conflictTrialBalanceBalanceText :: Language -> Text -> Text -> Text
conflictTrialBalanceBalanceText lang tip balance =
    conflictTrialBalanceBalance (localeOf lang) balance tip


conflictTrialBalanceSeparatorText :: Language -> Text
conflictTrialBalanceSeparatorText lang = conflictTrialBalanceSeparator (localeOf lang)


conflictNoTrialBalanceDiffText :: Language -> Text
conflictNoTrialBalanceDiffText lang = conflictNoTrialBalanceDiff (localeOf lang)


conflictGuidanceText :: Language -> Text
conflictGuidanceText lang = conflictGuidance (localeOf lang)


resolveDoneText :: Language -> Text -> Text
resolveDoneText lang = resolveDone (localeOf lang)


resolveNoConflictText :: Language -> Text
resolveNoConflictText lang = resolveNoConflict (localeOf lang)


resolveMergeableText :: Language -> Text
resolveMergeableText lang = resolveMergeable (localeOf lang)


resolveBadTipText :: Language -> Text -> Text
resolveBadTipText lang = resolveBadTip (localeOf lang)


resolveAmbiguousText :: Language -> Text -> Text
resolveAmbiguousText lang = resolveAmbiguous (localeOf lang)


resolveEmptyReasonText :: Language -> Text
resolveEmptyReasonText lang = resolveEmptyReason (localeOf lang)


resolveFailedText :: Language -> Text -> Text
resolveFailedText lang = resolveFailed (localeOf lang)


resolveApprovalRequiredText :: Language -> Text
resolveApprovalRequiredText lang = resolveApprovalRequired (localeOf lang)
