{-# LANGUAGE TemplateHaskell #-}

{- | 文言：画面を開かないサブコマンド（init・migrate・peer recover・rotate-keys）。
文言の正本は @messages/cli/maintenance/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Maintenance
    ( initMissingOptionsText
    , terminalRequiredConfirmText
    , terminalRequiredInputText
    , createBookFailedText
    , bookCreatedText
    , recoveryWriteDownText
    , recoveryHideText
    , recoveryCannotHideText
    , recoveryRetryText
    , recoveryConfirmPromptText
    , recoveryInputPromptText
    , recoveryProceedText
    , recoveryCancelledText
    , recoveryCodeUnreadableText
    , migrationCheckedText
    , migrationDoneText
    , recoveredVerifiedText
    , keysRotatedText
    , passkeyResetText
    , recoveredKeysPendingText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Infrastructure.OpenBook (RecoveryCheck (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/maintenance"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


initMissingOptionsText :: Language -> Text
initMissingOptionsText lang = initMissingOptions (localeOf lang)


terminalRequiredConfirmText :: Language -> Text
terminalRequiredConfirmText lang = terminalRequiredConfirm (localeOf lang)


terminalRequiredInputText :: Language -> Text
terminalRequiredInputText lang = terminalRequiredInput (localeOf lang)


createBookFailedText :: Language -> Text
createBookFailedText lang = createBookFailed (localeOf lang)


bookCreatedText :: Language -> Text
bookCreatedText lang = bookCreated (localeOf lang)


recoveryWriteDownText :: Language -> Text
recoveryWriteDownText lang = recoveryWriteDown (localeOf lang)


recoveryHideText :: Language -> Text
recoveryHideText lang = recoveryHide (localeOf lang)


recoveryCannotHideText :: Language -> Text
recoveryCannotHideText lang = recoveryCannotHide (localeOf lang)


recoveryRetryText :: Language -> Text
recoveryRetryText lang = recoveryMismatch (localeOf lang)


recoveryConfirmPromptText :: Language -> RecoveryCheck -> Text
recoveryConfirmPromptText lang check =
    recoveryConfirmPrompt (localeOf lang) (askedFirst check) (askedSecond check)


recoveryInputPromptText :: Language -> Text
recoveryInputPromptText lang = recoveryInputPrompt (localeOf lang)


recoveryProceedText :: Language -> Text
recoveryProceedText lang = recoveryProceed (localeOf lang)


recoveryCancelledText :: Language -> Text
recoveryCancelledText lang = recoveryCancelled (localeOf lang)


recoveryCodeUnreadableText :: Language -> Text
recoveryCodeUnreadableText lang = recoveryCodeUnreadable (localeOf lang)


migrationCheckedText :: Language -> Int -> Text
migrationCheckedText lang = migrationChecked (localeOf lang)


migrationDoneText :: Language -> Int -> Text
migrationDoneText lang = migrationDone (localeOf lang)


recoveredVerifiedText :: Language -> Int -> Text
recoveredVerifiedText lang = recoveredVerified (localeOf lang)


passkeyResetText :: Language -> Text
passkeyResetText lang = passkeyReset (localeOf lang)


recoveredKeysPendingText :: Language -> Text
recoveredKeysPendingText lang = recoveredKeysPending (localeOf lang)


keysRotatedText :: Language -> Int -> Text
keysRotatedText lang = keysRotated (localeOf lang)
