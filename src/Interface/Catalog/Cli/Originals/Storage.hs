{-# LANGUAGE TemplateHaskell #-}

-- | 文言：保存先の所在・検証・走査（設計書 9.12）（正本は @messages/cli/originals/storage/@）。
module Interface.Catalog.Cli.Originals.Storage
    ( singleLocationLines
    , noLocationText
    , providerText
    , operationText
    , availabilityText
    , elapsedText
    , verifyResultText
    , errKeyUnavailableText
    , errStorageConfigText
    , scanWaitingText
    , scanDoneText
    , scanTruncatedText
    , scanDespiteText
    , putDoneText
    , s3CredentialsMissingText
    , errErasureSealText
    , errErasureLocationUnavailableText
    , storageErrorText
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Storage.Location (Availability (..), VerificationResult (..))
import Domain.Storage.Provider (ProviderType (..), StorageOperation (..))
import Infrastructure.OpenBook (StorageError (..))
import Interface.Catalog.Language (Language, localeOf)


$( haraglideDispatcher
    defaultSettings {settingsDirectory = "messages/cli/originals/storage", settingsBaseLocale = "en"}
    ["en", "ja"]
 )


singleLocationLines :: Language -> Int -> [Text]
singleLocationLines lang count = [singleLocation (localeOf lang) count | count > 0]


noLocationText :: Language -> Text
noLocationText lang = noLocation (localeOf lang)


providerText :: Language -> ProviderType -> Text
providerText lang = \case
    LocalFilesystem -> providerLocal loc
    ExternalDisk -> providerExternal loc
    NetworkFilesystem -> providerNetwork loc
    ObjectStorage -> providerObject loc
    PeerHosted -> providerPeer loc
    where
        loc = localeOf lang


operationText :: Language -> StorageOperation -> Text
operationText lang = \case
    ListObjects -> opList loc
    ReadObject -> opRead loc
    WriteObject -> opWrite loc
    VerifyObject -> opVerify loc
    DeleteObject -> opDelete loc
    MoveObject -> opMove loc
    GetMetadata -> opMetadata loc
    CheckAvailability -> opAvailability loc
    CheckRetention -> opRetention loc
    EnumerateCandidates -> opEnumerate loc
    where
        loc = localeOf lang


availabilityText :: Language -> Availability -> Text
availabilityText lang = \case
    Claimed -> availClaimed loc
    Verified -> availVerified loc
    Online -> availOnline loc
    Offline -> availOffline loc
    Unreachable -> availUnreachable loc
    Missing -> availMissing loc
    Corrupted -> availCorrupted loc
    Unknown -> availUnknown loc
    where
        loc = localeOf lang


elapsedText :: Language -> Int -> Text
elapsedText lang seconds
    | seconds >= 86400 = elapsedDays loc (seconds `div` 86400)
    | seconds >= 3600 = elapsedHours loc (seconds `div` 3600)
    | seconds >= 60 = elapsedMinutes loc (seconds `div` 60)
    | otherwise = elapsedNow loc
    where
        loc = localeOf lang


verifyResultText :: Language -> VerificationResult -> Text
verifyResultText lang = \case
    Passed -> verifyPassed loc
    _ -> verifyFailed loc
    where
        loc = localeOf lang


errKeyUnavailableText :: Language -> Text
errKeyUnavailableText lang = errKeyUnavailable (localeOf lang)


errStorageConfigText :: Language -> Text
errStorageConfigText lang = errStorageConfig (localeOf lang)


scanWaitingText :: Language -> Text
scanWaitingText lang = scanWaiting (localeOf lang)


scanDoneText :: Language -> Int -> Int -> Int -> Int -> Text
scanDoneText lang candidates identified recorded skipped =
    scanDone (localeOf lang) candidates identified recorded skipped


scanTruncatedText :: Language -> Text
scanTruncatedText lang = scanTruncated (localeOf lang)


scanDespiteText :: Language -> Text
scanDespiteText lang = scanDespite (localeOf lang)


putDoneText :: Language -> Text
putDoneText lang = putDone (localeOf lang)


s3CredentialsMissingText :: Language -> Text
s3CredentialsMissingText lang = s3CredentialsMissing (localeOf lang)


errErasureSealText :: Language -> Text
errErasureSealText lang = errErasureSeal (localeOf lang)


errErasureLocationUnavailableText :: Language -> Text
errErasureLocationUnavailableText lang = errErasureLocationUnavailable (localeOf lang)


storageErrorText :: Language -> StorageError -> Text
storageErrorText lang = \case
    ProviderUnreachable -> errStorageUnreachable loc
    PermissionDenied -> errStoragePermission loc
    ObjectMissing -> errStorageMissing loc
    StorageFull -> errStorageFull loc
    UnsupportedOperation op -> errStorageUnsupported loc (operationText lang op)
    ProviderFailure -> errStorageFailure loc
    BadHash -> errStorageBadHash loc
    EndpointUnsupported -> errStorageEndpoint loc
    where
        loc = localeOf lang
