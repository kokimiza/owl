-- | 同期のプロセスの最後の状態のファイル（設計書 9.9.1）。会計データを含まない。
module Infrastructure.Sync.Control.Status
    ( syncStatusFile
    , saveSyncStatus
    , clearSyncStatus
    , loadSyncStatus
    , removeQuietly
    )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (guard, when)
import Data.Aeson (object, (.:), (.:?), (.=))
import Data.List (find)
import Data.Text (Text)
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))
import Text.Read (readMaybe)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Text qualified as T

import Infrastructure.Store.Layout (readStrict, stateDir, writeDurably)
import Query.NetworkPulse
    ( EngineStop (..)
    , IoFailure (..)
    , LinkStatus (..)
    , ListenFailure (..)
    , StorageNoticeKind (..)
    , TrustCheck (..)
    )
import Query.SyncView (SavedStatus (..), SyncView (..))


syncStatusFile :: FilePath -> FilePath
syncStatusFile root = stateDir root </> "sync-status.json"


-- | 読み手が開いている間は Windows で置き換えられないことがある。書けなければ 'False'（呼び出す側が次の機会に書く）。
saveSyncStatus :: FilePath -> SyncView -> IO Bool
saveSyncStatus root v =
    either (const False) (const True)
        <$> try @IOException (writeDurably root True (syncStatusFile root) (Aeson.encode (statusValue v)))


clearSyncStatus :: FilePath -> IO ()
clearSyncStatus = removeQuietly . syncStatusFile


loadSyncStatus :: FilePath -> IO SavedStatus
loadSyncStatus root = do
    exists <- doesFileExist (syncStatusFile root)
    if not exists
        then pure NoStatus
        else do
            bytes <- try @IOException (readStrict (syncStatusFile root))
            pure (maybe UnreadableStatus SavedStatus (either (const Nothing) decodeStatus bytes))
    where
        decodeStatus bytes = Aeson.decodeStrict bytes >>= Aeson.parseMaybe statusParser


-- | なければ何もしない。読み手が開いていて消せなければ、少し待って試し直す。
removeQuietly :: FilePath -> IO ()
removeQuietly path = go (10 :: Int)
    where
        go attempts = do
            exists <- doesFileExist path
            when exists do
                removed <- try @IOException (removeFile path)
                case removed of
                    Left _ | attempts > 1 -> threadDelay 50000 >> go (attempts - 1)
                    _ -> pure ()


-- * 状態の符号化


statusVersion :: Int
statusVersion = 1


statusValue :: SyncView -> Aeson.Value
statusValue v =
    object
        [ "version" .= statusVersion
        , "link" .= linkName (syncLink v)
        , "address" .= syncAddress v
        , "peers" .= syncPeers v
        , "startedAt" .= syncStartedAt v
        , "changedAt" .= syncChangedAt v
        , "notices" .= map noticeName (syncExchangeNotices v)
        ]


statusParser :: Aeson.Value -> Aeson.Parser SyncView
statusParser = Aeson.withObject "sync status" \o -> do
    version <- o .: "version"
    guard (version == statusVersion)
    name <- o .: "link"
    link <- maybe (fail "unknown link") pure (lookup name linkNames)
    names <- o .:? "notices" Aeson..!= []
    notices <- maybe (fail "unknown notice") pure (traverse parseNotice names)
    SyncView link
        <$> o .:? "address"
        <*> o .: "peers"
        <*> o .: "startedAt"
        <*> o .: "changedAt"
        <*> pure notices


linkName :: LinkStatus -> Maybe Text
linkName link = fst <$> find ((== link) . snd) linkNames


-- | 状態とその名前。ここにない名前は読まない。
linkNames :: [(Text, LinkStatus)]
linkNames =
    [ ("starting", EngineAbsent)
    , ("online", Online)
    , ("network-down", Unreachable NetworkDown)
    , ("network-unreachable", Unreachable NetworkUnreachable)
    , ("host-unreachable", Unreachable HostUnreachable)
    , ("connection-reset", Unreachable ConnectionReset)
    , ("io-failure", Unreachable OtherIoFailure)
    , ("engine-missing", EngineLost EngineMissing)
    , ("engine-crashed", EngineLost EngineCrashed)
    , ("engine-untrusted", EngineLost EngineUntrusted)
    , ("peer-id-unreadable", EngineLost PeerIdUnreadable)
    , ("address-in-use", EngineLost (ListenFailed AddressInUse))
    , ("address-not-available", EngineLost (ListenFailed AddressNotAvailable))
    , ("permission-denied", EngineLost (ListenFailed PermissionDenied))
    , ("tls-failure", EngineLost (ListenFailed TlsFailure))
    , ("listen-failed", EngineLost (ListenFailed OtherListenFailure))
    ]


-- | 注意の名前と件数。会計データは含まない。
noticeName :: TrustCheck -> Text
noticeName = \case
    BehindControlFound -> "behind-control"
    ControlUnconfirmedFound -> "control-unconfirmed"
    AttestationSkippedFound -> "attestation-skipped"
    AttestationFailedFound -> "attestation-failed"
    EnvelopesUndeliveredFound -> "envelopes-undelivered"
    WitnessContradictionFound -> "witness-contradiction"
    DiscardFailedFound -> "discard-failed"
    MergeFailedFound -> "merge-failed"
    RecoveryChoiceUnconfirmedFound -> "recovery-choice-unconfirmed"
    RecoveryDivergedFound -> "recovery-diverged"
    StorageNoticeFound kind count -> storageNoticeName kind <> ":" <> T.pack (show count)
    _ -> "other"


storageNoticeKinds :: [StorageNoticeKind]
storageNoticeKinds =
    [ ErasureUnfinishedNotice
    , ErasureUncheckedNotice
    , ErasureWithheldNotice
    , PackingUnfinishedNotice
    , AsideUnwrittenNotice
    , LabelUnwrittenNotice
    , DiscardsUnreadNotice
    , DiscardingUnfinishedNotice
    , LeftUnsettledNotice
    , CopiesUnwrittenNotice
    , CopiesUnusedNotice
    , StraysNotice
    ]


storageNoticeName :: StorageNoticeKind -> Text
storageNoticeName = \case
    ErasureUnfinishedNotice -> "erasure-unfinished"
    ErasureUncheckedNotice -> "erasure-unchecked"
    ErasureWithheldNotice -> "erasure-withheld"
    PackingUnfinishedNotice -> "packing-unfinished"
    AsideUnwrittenNotice -> "aside-unwritten"
    LabelUnwrittenNotice -> "label-unwritten"
    DiscardsUnreadNotice -> "discards-unread"
    DiscardingUnfinishedNotice -> "discarding-unfinished"
    LeftUnsettledNotice -> "left-unsettled"
    CopiesUnwrittenNotice -> "copies-unwritten"
    CopiesUnusedNotice -> "copies-unused"
    StraysNotice -> "strays"


parseNotice :: Text -> Maybe TrustCheck
parseNotice name = case name of
    "behind-control" -> Just BehindControlFound
    "control-unconfirmed" -> Just ControlUnconfirmedFound
    "attestation-skipped" -> Just AttestationSkippedFound
    "attestation-failed" -> Just AttestationFailedFound
    "envelopes-undelivered" -> Just EnvelopesUndeliveredFound
    "witness-contradiction" -> Just WitnessContradictionFound
    "discard-failed" -> Just DiscardFailedFound
    "merge-failed" -> Just MergeFailedFound
    "recovery-choice-unconfirmed" -> Just RecoveryChoiceUnconfirmedFound
    "recovery-diverged" -> Just RecoveryDivergedFound
    _ -> case T.splitOn ":" name of
        [kind, count] ->
            StorageNoticeFound
                <$> lookup kind [(storageNoticeName k, k) | k <- storageNoticeKinds]
                <*> readMaybe (T.unpack count)
        _ -> Nothing
