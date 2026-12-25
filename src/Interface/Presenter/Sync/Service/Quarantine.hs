-- | Quarantine の一覧と取り除き（設計書 9.11.6）。
module Interface.Presenter.Sync.Service.Quarantine
    ( presentQuarantine
    , reasonText
    , presentQuarantineDiscarded
    , presentQuarantineNotFound
    , presentQuarantineAmbiguous
    , presentQuarantineProtected
    , presentQuarantineDiscardFailed
    )
where

import Data.Text (Text)
import Data.UUID.Types (UUID)

import Data.UUID.Types qualified as UUID

import Infrastructure.OpenBook (QuarantineReason (..), Quarantined (..), quarantineWaiting)
import Interface.Catalog.Cli.Sync
import Interface.Catalog.Language (Language)
import Interface.Presenter.Book.Maintenance (Outcome (..))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Presenter.Sync.Service.Common


-- | Quarantine の一覧（9.11.6）。中身の平文は示さない。
presentQuarantine :: Language -> [Quarantined] -> Outcome
presentQuarantine lang items
    | null items = succeeded [quarantineEmptyText lang]
    | otherwise =
        warned
            ( quarantineHeadingText lang waiting (length items)
                : map itemLine items
            )
    where
        waiting = quarantineWaiting items
        itemLine item =
            quarantineItemText
                lang
                (UUID.toText (quarantinedObject item))
                (reasonText lang (quarantinedReason item))
                (maybe (quarantineUnknownText lang) UUID.toText (quarantinedFrom item))
                (maybe (quarantineUnknownText lang) instant (quarantinedAt item))


reasonText :: Language -> Maybe QuarantineReason -> Text
reasonText lang = \case
    Nothing -> reasonAwaitingVerificationText lang
    Just Malformed -> reasonMalformedText lang
    Just UnsupportedVersion -> reasonUnsupportedVersionText lang
    Just ForeignRepository -> reasonForeignRepositoryText lang
    Just Undecryptable -> reasonUndecryptableText lang
    Just AwaitingKey -> reasonAwaitingKeyText lang
    Just NonCanonical -> reasonNonCanonicalText lang
    Just InvalidSignature -> reasonInvalidSignatureText lang
    Just RevokedPeer -> reasonRevokedPeerText lang
    Just Unauthorized -> reasonUnauthorizedText lang
    Just SchemaViolation -> reasonSchemaViolationText lang
    Just DagViolation -> reasonDagViolationText lang
    Just EquivocationReason -> reasonEquivocationText lang
    Just DomainViolation -> reasonDomainViolationText lang
    Just DanglingReference -> reasonDanglingReferenceText lang
    Just AwaitingParent -> reasonAwaitingParentText lang
    Just AwaitingMembership -> reasonAwaitingMembershipText lang
    Just ApprovalInvalid -> reasonApprovalInvalidText lang
    Just SessionInvalid -> reasonSessionInvalidText lang
    Just CredentialProofInvalid -> reasonCredentialProofInvalidText lang
    Just ApprovalRequired -> reasonApprovalRequiredText lang
    Just AwaitingRedaction -> reasonAwaitingRedactionText lang


presentQuarantineDiscarded :: Language -> UUID -> Outcome
presentQuarantineDiscarded lang objectId =
    succeeded [quarantineDiscardedText lang (UUID.toText objectId)]


presentQuarantineNotFound :: Language -> Text -> Outcome
presentQuarantineNotFound lang wanted =
    Outcome (Notice Failed [quarantineNotFoundText lang wanted]) 1


presentQuarantineAmbiguous :: Language -> Text -> Outcome
presentQuarantineAmbiguous lang wanted =
    Outcome (Notice Failed [quarantineAmbiguousText lang wanted]) 2


presentQuarantineProtected :: Language -> UUID -> Outcome
presentQuarantineProtected lang objectId =
    Outcome (Notice Failed [quarantineProtectedText lang (UUID.toText objectId)]) 1


presentQuarantineDiscardFailed :: Language -> UUID -> Outcome
presentQuarantineDiscardFailed lang objectId =
    Outcome (Notice Failed [quarantineDiscardFailedText lang (UUID.toText objectId)]) 4
