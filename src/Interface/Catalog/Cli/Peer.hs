{-# LANGUAGE TemplateHaskell #-}

{- | 文言：端末の登録・失効・ペアリング（@owl peer@）。
文言の正本は @messages/cli/peer/@ の JSON 定義。
-}
module Interface.Catalog.Cli.Peer
    ( inviteCodeText
    , inviteWaitingText
    , inviteApproveText
    , inviteJoinedText
    , joinFingerprintText
    , joinDoneText
    , membersHeadingText
    , memberLineText
    , memberSelfText
    , memberActiveText
    , memberRevokedText
    , roleOwnerText
    , roleBookkeeperText
    , roleViewerText
    , noOrganizationText
    , noBookCopyText
    , bookMismatchText
    , alreadyMemberText
    , pairingFailedText
    , inviteExpiredText
    , recoveryCodeMismatchText
    , keyUnavailableText
    , notMemberText
    , roleChangedText
    , reviewInvitationsText
    , revokedText
    , reviewHeadingText
    , reviewRecordText
    , reviewDeviceText
    , reviewUserText
    , reviewUnadoptedText
    , reviewTrustedText
    , reviewTrustedUnknownText
    , peerNotFoundText
    , peerAmbiguousText
    , badInviteCodeText
    , badAddressText
    , terminalRequiredText
    , recoveryPromptText
    , badReasonText
    , recoveryPurposeText
    , recoveryNewestText
    , recoveryRevokesText
    , recoveryRevokesNoneText
    , recoveryRefusesText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Data.Text qualified as T

import Interface.Catalog.Failure (listSeparator)
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/peer"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


inviteCodeText :: Language -> Text -> Text
inviteCodeText lang code = inviteCode (localeOf lang) code


inviteWaitingText :: Language -> Text
inviteWaitingText lang = inviteWaiting (localeOf lang)


inviteApproveText :: Language -> Text -> Text
inviteApproveText lang fingerprint = inviteApprove (localeOf lang) fingerprint


inviteJoinedText :: Language -> Text -> Text
inviteJoinedText lang peer = inviteJoined (localeOf lang) peer


joinFingerprintText :: Language -> Text -> Text
joinFingerprintText lang fingerprint = joinFingerprint (localeOf lang) fingerprint


joinDoneText :: Language -> Int -> Text
joinDoneText lang epoch = joinDone (localeOf lang) epoch


membersHeadingText :: Language -> Int -> Text
membersHeadingText lang epoch = membersHeading (localeOf lang) epoch


memberLineText :: Language -> Text -> Text -> Text -> Text
memberLineText lang peer role state = memberLine (localeOf lang) peer role state


memberSelfText :: Language -> Text
memberSelfText lang = memberSelf (localeOf lang)


memberActiveText :: Language -> Text
memberActiveText lang = memberActive (localeOf lang)


memberRevokedText :: Language -> Int -> Text
memberRevokedText lang epoch = memberRevoked (localeOf lang) epoch


roleOwnerText :: Language -> Text
roleOwnerText lang = roleOwner (localeOf lang)


roleBookkeeperText :: Language -> Text
roleBookkeeperText lang = roleBookkeeper (localeOf lang)


roleViewerText :: Language -> Text
roleViewerText lang = roleViewer (localeOf lang)


noOrganizationText :: Language -> Text
noOrganizationText lang = noOrganization (localeOf lang)


noBookCopyText :: Language -> Text
noBookCopyText lang = noBookCopy (localeOf lang)


bookMismatchText :: Language -> Text
bookMismatchText lang = bookMismatch (localeOf lang)


alreadyMemberText :: Language -> Text
alreadyMemberText lang = alreadyMember (localeOf lang)


pairingFailedText :: Language -> Text
pairingFailedText lang = pairingFailed (localeOf lang)


inviteExpiredText :: Language -> Text
inviteExpiredText lang = inviteExpired (localeOf lang)


recoveryCodeMismatchText :: Language -> Text
recoveryCodeMismatchText lang = recoveryCodeMismatch (localeOf lang)


keyUnavailableText :: Language -> Text
keyUnavailableText lang = keyUnavailable (localeOf lang)


notMemberText :: Language -> Text
notMemberText lang = notMember (localeOf lang)


roleChangedText :: Language -> Int -> Text -> Text
roleChangedText lang epoch peer = roleChanged (localeOf lang) epoch peer


reviewInvitationsText :: Language -> Text
reviewInvitationsText lang = reviewInvitations (localeOf lang)


revokedText :: Language -> Int -> Text -> Text
revokedText lang epoch peer = revoked (localeOf lang) epoch peer


reviewHeadingText :: Language -> Int -> Text
reviewHeadingText lang count = reviewHeading (localeOf lang) count


reviewRecordText :: Language -> Text -> Text -> Text
reviewRecordText lang tx at = reviewRecord (localeOf lang) at tx


reviewDeviceText :: Language -> Text -> Text
reviewDeviceText lang peer = reviewDevice (localeOf lang) peer


reviewUserText :: Language -> Text -> Text
reviewUserText lang name = reviewUser (localeOf lang) name


reviewUnadoptedText :: Language -> Text -> Int -> [Text] -> Text
reviewUnadoptedText lang enrolled index uses =
    reviewUnadopted (localeOf lang) enrolled index (T.intercalate listSeparator uses)


reviewTrustedText :: Language -> Text -> Text
reviewTrustedText lang tx = reviewTrusted (localeOf lang) tx


reviewTrustedUnknownText :: Language -> Text -> Text
reviewTrustedUnknownText lang tx = reviewTrustedUnknown (localeOf lang) tx


peerNotFoundText :: Language -> Text -> Text
peerNotFoundText lang peer = peerNotFound (localeOf lang) peer


peerAmbiguousText :: Language -> Text -> Text
peerAmbiguousText lang peer = peerAmbiguous (localeOf lang) peer


badInviteCodeText :: Language -> Text
badInviteCodeText lang = badInviteCode (localeOf lang)


badAddressText :: Language -> Text -> Text
badAddressText lang address = badAddress (localeOf lang) address


terminalRequiredText :: Language -> Text
terminalRequiredText lang = terminalRequired (localeOf lang)


recoveryPromptText :: Language -> Text
recoveryPromptText lang = recoveryPrompt (localeOf lang)


badReasonText :: Language -> Text
badReasonText lang = badReason (localeOf lang)


recoveryPurposeText :: Language -> Text
recoveryPurposeText lang = recoveryPurpose (localeOf lang)


recoveryNewestText :: Language -> Text -> Text
recoveryNewestText lang = recoveryNewest (localeOf lang)


recoveryRevokesText :: Language -> Int -> Text
recoveryRevokesText lang = recoveryRevokes (localeOf lang)


recoveryRevokesNoneText :: Language -> Text
recoveryRevokesNoneText lang = recoveryRevokesNone (localeOf lang)


recoveryRefusesText :: Language -> Text
recoveryRefusesText lang = recoveryRefuses (localeOf lang)
