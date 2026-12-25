-- | 原本の所在と検証の出力
module Query.Export.Storage
    ( storageLocationValue
    , providerTypeCode
    , availabilityCode
    , verificationKindCode
    , verificationResultCode
    )
where

import Data.Text (Text)

import Domain.Book (BookState, bookStorage)
import Domain.Storage
    ( Availability (..)
    , LocationInput (..)
    , Observation (..)
    , ProviderType (..)
    , StorageLocation
    , Verification (..)
    , VerificationKind (..)
    , VerificationResult (..)
    , currentObservation
    , findStorage
    , lastVerifiedAt
    , locationId
    , locationInput
    , locationVerifications
    , providerType
    , storageInput
    )
import Query.Export.Document
import Query.Export.Value


{- | 原本を最後に観測した保存先の区画。封をした所在と保管者の名前は出さず、
観測した状態・時刻と検証の記録だけを示す（過去の確認を現在の状態として扱わない、ST4）。
-}
storageLocationValue :: BookState -> StorageLocation -> ExportValue
storageLocationValue state location =
    ValueObject
        [ ("location_id", text (idText (locationId location)))
        , ("evidence_id", text (idText (locationEvidence input)))
        , ("storage_id", text (idText (locationStorage input)))
        , ("provider_type", maybeText (providerTypeCode . providerType . storageInput <$> provider))
        , ("availability", maybeText (availabilityCode . observedAvailability <$> observation))
        , ("observed_at", maybeText (timeText . observedAt <$> observation))
        , ("last_verified_at", maybeText (timeText <$> lastVerifiedAt location))
        , ("verifications", ValueList (map verificationValue (locationVerifications location)))
        ]
    where
        input = locationInput location
        provider = findStorage (locationStorage input) (bookStorage state)
        observation = currentObservation location
        verificationValue verification =
            ValueObject
                [ ("verification_id", text (idText (verificationId verification)))
                , ("kind", text (verificationKindCode (verificationKind verification)))
                , ("verified_at", text (timeText (verifiedAt verification)))
                , ("result", text (verificationResultCode (verificationResult verification)))
                ]


providerTypeCode :: ProviderType -> Text
providerTypeCode = \case
    LocalFilesystem -> "local-filesystem"
    ExternalDisk -> "external-disk"
    NetworkFilesystem -> "network-filesystem"
    ObjectStorage -> "object-storage"
    PeerHosted -> "peer-hosted"


availabilityCode :: Availability -> Text
availabilityCode = \case
    Claimed -> "claimed"
    Verified -> "verified"
    Online -> "online"
    Offline -> "offline"
    Unreachable -> "unreachable"
    Missing -> "missing"
    Corrupted -> "corrupted"
    Unknown -> "unknown"


verificationKindCode :: VerificationKind -> Text
verificationKindCode = \case
    MetadataRegistered -> "metadata-registered"
    ContentHashVerified -> "content-hash-verified"
    StorageObjectExists -> "storage-object-exists"
    StorageObjectReadable -> "storage-object-readable"
    OriginalFormatReadable -> "original-format-readable"
    RetentionPolicyChecked -> "retention-policy-checked"
    BackupChecked -> "backup-checked"
    Searchable -> "searchable"
    RetrievalTested -> "retrieval-tested"


verificationResultCode :: VerificationResult -> Text
verificationResultCode = \case
    Passed -> "passed"
    Failed _ -> "failed"
    NotPerformed _ -> "not-performed"
