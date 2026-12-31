{-# LANGUAGE TemplateHaskell #-}

{- | 文言：利用者と本人確認（@owl actor@・@signin@・@signout@・@whoami@）。
文言の正本は @messages/cli/actor/@ の JSON 定義。
主体の段（名乗り・登録・サインイン・承認）を混ぜない文面にする（AU6）。
-}
module Interface.Catalog.Cli.Actor
    ( actorAmbiguousText
    , actorLineText
    , actorNotFoundText
    , actorsHeadingText
    , approvalContentText
    , subjectDeclaredText
    , subjectRegisteredText
    , subjectSignedInText
    , subjectApprovedText
    , approvalNeededText
    , badInviteCodeText
    , badReasonText
    , credentialActiveText
    , credentialLineText
    , credentialNotFoundText
    , credentialRevokedText
    , credentialRevokedDoneText
    , defaultSavedText
    , invitationAmbiguousText
    , invitationLapsedText
    , invitationLineText
    , invitationNotFoundText
    , invitationInactiveText
    , invitationOpenText
    , invitationUsedText
    , invitationWithdrawnText
    , invitationWithdrawnForText
    , noInvitationsText
    , inviteBookMismatchText
    , inviteCodeText
    , joinDoneText
    , noActorsText
    , noApproverText
    , noOrganizationText
    , notSignedInText
    , passkeyAddedText
    , passkeyDisclosureText
    , policyOptionalText
    , policyOptionalDoneText
    , policyRequiredText
    , policyRequiredDoneText
    , retiredText
    , retiredDevicesText
    , retiredDeviceText
    , roleChangedText
    , roleMemberText
    , roleNoneText
    , roleOwnerText
    , setupAlreadyText
    , setupAskNameText
    , setupAskPasskeyText
    , setupAskPolicyText
    , setupLaterText
    , setupSpareText
    , setupDoneText
    , signInDoneText
    , signOutDoneText
    , stateActiveText
    , stateRetiredText
    , whoDeclaredText
    , whoPolicyText
    , whoRegisteredText
    , whoSignedInText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/actor"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


actorAmbiguousText :: Language -> Text -> Text
actorAmbiguousText lang p0 = actorAmbiguous (localeOf lang) p0


actorLineText :: Language -> Text -> Text -> Text -> Text -> Text
actorLineText lang p0 p1 p2 p3 = actorLine (localeOf lang) p0 p1 p2 p3


actorNotFoundText :: Language -> Text -> Text
actorNotFoundText lang p0 = actorNotFound (localeOf lang) p0


actorsHeadingText :: Language -> Int -> Text -> Text
actorsHeadingText lang p0 p1 = actorsHeading (localeOf lang) p0 p1


approvalContentText :: Language -> Text -> Text
approvalContentText lang p0 = approvalContent (localeOf lang) p0


approvalNeededText :: Language -> Text
approvalNeededText lang = approvalNeeded (localeOf lang)


badInviteCodeText :: Language -> Text
badInviteCodeText lang = badInviteCode (localeOf lang)


badReasonText :: Language -> Text
badReasonText lang = badReason (localeOf lang)


credentialActiveText :: Language -> Text
credentialActiveText lang = credentialActive (localeOf lang)


credentialLineText :: Language -> Text -> Text -> Text
credentialLineText lang p0 p1 = credentialLine (localeOf lang) p0 p1


credentialNotFoundText :: Language -> Text -> Text
credentialNotFoundText lang p0 = credentialNotFound (localeOf lang) p0


credentialRevokedText :: Language -> Text
credentialRevokedText lang = credentialRevoked (localeOf lang)


credentialRevokedDoneText :: Language -> Text -> Text
credentialRevokedDoneText lang p0 = credentialRevokedDone (localeOf lang) p0


defaultSavedText :: Language -> Text -> Text
defaultSavedText lang p0 = defaultSaved (localeOf lang) p0


inviteBookMismatchText :: Language -> Text
inviteBookMismatchText lang = inviteBookMismatch (localeOf lang)


inviteCodeText :: Language -> Text -> Text
inviteCodeText lang p0 = inviteCode (localeOf lang) p0


joinDoneText :: Language -> Text -> Text
joinDoneText lang p0 = joinDone (localeOf lang) p0


noActorsText :: Language -> Text
noActorsText lang = noActors (localeOf lang)


noApproverText :: Language -> Text
noApproverText lang = noApprover (localeOf lang)


noOrganizationText :: Language -> Text
noOrganizationText lang = noOrganization (localeOf lang)


notSignedInText :: Language -> Text
notSignedInText lang = notSignedIn (localeOf lang)


passkeyAddedText :: Language -> Text -> Text
passkeyAddedText lang p0 = passkeyAdded (localeOf lang) p0


passkeyDisclosureText :: Language -> Text
passkeyDisclosureText lang = passkeyDisclosure (localeOf lang)


policyOptionalText :: Language -> Text
policyOptionalText lang = policyOptional (localeOf lang)


policyOptionalDoneText :: Language -> Text
policyOptionalDoneText lang = policyOptionalDone (localeOf lang)


policyRequiredText :: Language -> Text
policyRequiredText lang = policyRequired (localeOf lang)


policyRequiredDoneText :: Language -> Text
policyRequiredDoneText lang = policyRequiredDone (localeOf lang)


retiredText :: Language -> Text -> Text
retiredText lang p0 = retired (localeOf lang) p0


retiredDevicesText :: Language -> Text
retiredDevicesText lang = retiredDevices (localeOf lang)


retiredDeviceText :: Language -> Text -> Text
retiredDeviceText lang p0 = retiredDevice (localeOf lang) p0


roleChangedText :: Language -> Text -> Text -> Text
roleChangedText lang p0 p1 = roleChanged (localeOf lang) p0 p1


roleMemberText :: Language -> Text
roleMemberText lang = roleMember (localeOf lang)


roleNoneText :: Language -> Text
roleNoneText lang = roleNone (localeOf lang)


roleOwnerText :: Language -> Text
roleOwnerText lang = roleOwner (localeOf lang)


setupAlreadyText :: Language -> Text
setupAlreadyText lang = setupAlready (localeOf lang)


setupDoneText :: Language -> Text -> Text -> Text
setupDoneText lang p0 p1 = setupDone (localeOf lang) p0 p1


signInDoneText :: Language -> Text -> Text -> Text
signInDoneText lang p0 p1 = signInDone (localeOf lang) p0 p1


signOutDoneText :: Language -> Text
signOutDoneText lang = signOutDone (localeOf lang)


stateActiveText :: Language -> Text
stateActiveText lang = stateActive (localeOf lang)


stateRetiredText :: Language -> Text
stateRetiredText lang = stateRetired (localeOf lang)


whoDeclaredText :: Language -> Text -> Text
whoDeclaredText lang p0 = whoDeclared (localeOf lang) p0


whoPolicyText :: Language -> Text -> Text
whoPolicyText lang p0 = whoPolicy (localeOf lang) p0


whoRegisteredText :: Language -> Text -> Text -> Text
whoRegisteredText lang p0 p1 = whoRegistered (localeOf lang) p0 p1


whoSignedInText :: Language -> Text -> Text -> Text -> Text
whoSignedInText lang p0 p1 p2 = whoSignedIn (localeOf lang) p0 p1 p2


subjectDeclaredText :: Language -> Text -> Text
subjectDeclaredText lang p0 = subjectDeclared (localeOf lang) p0


subjectRegisteredText :: Language -> Text -> Text
subjectRegisteredText lang p0 = subjectRegistered (localeOf lang) p0


subjectSignedInText :: Language -> Text -> Text
subjectSignedInText lang p0 = subjectSignedIn (localeOf lang) p0


subjectApprovedText :: Language -> Text -> Text
subjectApprovedText lang p0 = subjectApproved (localeOf lang) p0


setupAskNameText :: Language -> Text
setupAskNameText lang = setupAskName (localeOf lang)


setupAskPasskeyText :: Language -> Text
setupAskPasskeyText lang = setupAskPasskey (localeOf lang)


setupAskPolicyText :: Language -> Text
setupAskPolicyText lang = setupAskPolicy (localeOf lang)


setupLaterText :: Language -> Text
setupLaterText lang = setupLater (localeOf lang)


setupSpareText :: Language -> Text
setupSpareText lang = setupSpare (localeOf lang)


invitationAmbiguousText :: Language -> Text -> Text
invitationAmbiguousText lang p0 = invitationAmbiguous (localeOf lang) p0


invitationLapsedText :: Language -> Text
invitationLapsedText lang = invitationLapsed (localeOf lang)


invitationLineText :: Language -> Text -> Text -> Text -> Text -> Text
invitationLineText lang p0 p1 p2 p3 = invitationLine (localeOf lang) p0 p1 p2 p3


invitationNotFoundText :: Language -> Text -> Text
invitationNotFoundText lang p0 = invitationNotFound (localeOf lang) p0


invitationInactiveText :: Language -> Text
invitationInactiveText lang = invitationInactive (localeOf lang)


invitationOpenText :: Language -> Text
invitationOpenText lang = invitationOpen (localeOf lang)


invitationUsedText :: Language -> Text
invitationUsedText lang = invitationUsed (localeOf lang)


invitationWithdrawnText :: Language -> Text
invitationWithdrawnText lang = invitationWithdrawn (localeOf lang)


invitationWithdrawnForText :: Language -> Text -> Text
invitationWithdrawnForText lang p0 = invitationWithdrawnFor (localeOf lang) p0


noInvitationsText :: Language -> Text
noInvitationsText lang = noInvitations (localeOf lang)
