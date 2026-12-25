{-# LANGUAGE TemplateHaskell #-}

-- | 文言：Quarantine の一覧と、保留の理由（設計書 9.11.6）（正本は @messages/cli/sync/quarantine/@）。
module Interface.Catalog.Cli.Sync.Quarantine
    ( quarantineEmptyText
    , quarantineHeadingText
    , quarantineItemText
    , quarantineUnknownText
    , quarantineDiscardedText
    , quarantineNotFoundText
    , quarantineAmbiguousText
    , quarantineProtectedText
    , quarantineDiscardFailedText
    , reasonAwaitingVerificationText
    , reasonMalformedText
    , reasonUnsupportedVersionText
    , reasonForeignRepositoryText
    , reasonUndecryptableText
    , reasonAwaitingKeyText
    , reasonNonCanonicalText
    , reasonInvalidSignatureText
    , reasonRevokedPeerText
    , reasonUnauthorizedText
    , reasonSchemaViolationText
    , reasonDagViolationText
    , reasonEquivocationText
    , reasonDomainViolationText
    , reasonDanglingReferenceText
    , reasonAwaitingParentText
    , reasonAwaitingRedactionText
    , reasonAwaitingMembershipText
    , reasonApprovalInvalidText
    , reasonSessionInvalidText
    , reasonCredentialProofInvalidText
    , reasonApprovalRequiredText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/cli/sync/quarantine"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


quarantineEmptyText :: Language -> Text
quarantineEmptyText lang = quarantineEmpty (localeOf lang)


quarantineHeadingText :: Language -> Int -> Int -> Text
quarantineHeadingText = \lang waiting total -> quarantineHeading (localeOf lang) total waiting


quarantineItemText :: Language -> Text -> Text -> Text -> Text -> Text
quarantineItemText = \lang item reason from at -> quarantineItem (localeOf lang) at from item reason


quarantineUnknownText :: Language -> Text
quarantineUnknownText lang = quarantineUnknown (localeOf lang)


quarantineDiscardedText :: Language -> Text -> Text
quarantineDiscardedText lang = quarantineDiscarded (localeOf lang)


quarantineNotFoundText :: Language -> Text -> Text
quarantineNotFoundText lang = quarantineNotFound (localeOf lang)


quarantineAmbiguousText :: Language -> Text -> Text
quarantineAmbiguousText lang = quarantineAmbiguous (localeOf lang)


quarantineProtectedText :: Language -> Text -> Text
quarantineProtectedText lang = quarantineProtected (localeOf lang)


quarantineDiscardFailedText :: Language -> Text -> Text
quarantineDiscardFailedText lang = quarantineDiscardFailed (localeOf lang)


reasonAwaitingVerificationText :: Language -> Text
reasonAwaitingVerificationText lang = reasonAwaitingVerification (localeOf lang)


reasonMalformedText :: Language -> Text
reasonMalformedText lang = reasonMalformed (localeOf lang)


reasonUnsupportedVersionText :: Language -> Text
reasonUnsupportedVersionText lang = reasonUnsupportedVersion (localeOf lang)


reasonForeignRepositoryText :: Language -> Text
reasonForeignRepositoryText lang = reasonForeignRepository (localeOf lang)


reasonUndecryptableText :: Language -> Text
reasonUndecryptableText lang = reasonUndecryptable (localeOf lang)


reasonAwaitingKeyText :: Language -> Text
reasonAwaitingKeyText lang = reasonAwaitingKey (localeOf lang)


reasonNonCanonicalText :: Language -> Text
reasonNonCanonicalText lang = reasonNonCanonical (localeOf lang)


reasonInvalidSignatureText :: Language -> Text
reasonInvalidSignatureText lang = reasonInvalidSignature (localeOf lang)


reasonRevokedPeerText :: Language -> Text
reasonRevokedPeerText lang = reasonRevokedPeer (localeOf lang)


reasonUnauthorizedText :: Language -> Text
reasonUnauthorizedText lang = reasonUnauthorized (localeOf lang)


reasonSchemaViolationText :: Language -> Text
reasonSchemaViolationText lang = reasonSchemaViolation (localeOf lang)


reasonDagViolationText :: Language -> Text
reasonDagViolationText lang = reasonDagViolation (localeOf lang)


reasonEquivocationText :: Language -> Text
reasonEquivocationText lang = reasonEquivocation (localeOf lang)


reasonDomainViolationText :: Language -> Text
reasonDomainViolationText lang = reasonDomainViolation (localeOf lang)


reasonDanglingReferenceText :: Language -> Text
reasonDanglingReferenceText lang = reasonDanglingReference (localeOf lang)


reasonAwaitingParentText :: Language -> Text
reasonAwaitingParentText lang = reasonAwaitingParent (localeOf lang)


reasonAwaitingRedactionText :: Language -> Text
reasonAwaitingRedactionText lang = reasonAwaitingRedaction (localeOf lang)


reasonAwaitingMembershipText :: Language -> Text
reasonAwaitingMembershipText lang = reasonAwaitingMembership (localeOf lang)


reasonApprovalInvalidText :: Language -> Text
reasonApprovalInvalidText lang = reasonApprovalInvalid (localeOf lang)


reasonSessionInvalidText :: Language -> Text
reasonSessionInvalidText lang = reasonSessionInvalid (localeOf lang)


reasonCredentialProofInvalidText :: Language -> Text
reasonCredentialProofInvalidText lang = reasonCredentialProofInvalid (localeOf lang)


reasonApprovalRequiredText :: Language -> Text
reasonApprovalRequiredText lang = reasonApprovalRequired (localeOf lang)
