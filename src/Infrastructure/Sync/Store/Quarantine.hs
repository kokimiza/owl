-- | 受け取ったオブジェクトの隔離（9.11.5）。
module Infrastructure.Sync.Store.Quarantine
    ( QuarantineReason (..)
    , Quarantined (..)
    , attestationsDir
    , quarantineDir
    , quarantinePath
    , quarantineMetaPath
    , attestationPath
    , maxObjectBytes
    , storeQuarantined
    , writeMeta
    , listQuarantine
    , readMeta
    , discardQuarantine
    )
where

import Control.Monad (forM, when)
import Data.Aeson (object, (.:), (.=))
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeFile
    )
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as AesonTypes
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Infrastructure.Store.Layout (localDir, readStrict, storeDir, writeDurably)


-- | Quarantine の検証の失敗・待機の理由（9.11.6）。
data QuarantineReason
    = Malformed
    | UnsupportedVersion
    | ForeignRepository
    | Undecryptable
    | AwaitingKey
    | NonCanonical
    | InvalidSignature
    | RevokedPeer
    | Unauthorized
    | SchemaViolation
    | DagViolation
    | EquivocationReason
    | DomainViolation
    | DanglingReference
    | AwaitingParent
    | AwaitingMembership
    | -- | 承認の証拠が不正（6.25.4）
      ApprovalInvalid
    | -- | サインインのセッションが不正（6.25.3）
      SessionInvalid
    | -- | 所有の証明が欠けている・不正・余分（AU12）
      CredentialProofInvalid
    | -- | 承認必須の操作に承認がない（AU5）
      ApprovalRequired
    | -- | 値が欠けていて、それを抹消した宣言がまだ届いていない（9.15.3）
      AwaitingRedaction
    deriving stock (Eq, Show)


data Quarantined = Quarantined {
    quarantinedObject :: UUID
    , quarantinedFrom :: Maybe UUID
    , quarantinedReason :: Maybe QuarantineReason
    , quarantinedAt :: Maybe UTCTime
    }
    deriving stock (Eq, Show)


quarantineDir, attestationsDir :: FilePath -> FilePath
quarantineDir root = localDir root </> "quarantine"
attestationsDir root = storeDir root </> "attestations"


quarantinePath :: FilePath -> UUID -> FilePath
quarantinePath root objectId = quarantineDir root </> (UUID.toString objectId <> ".owl")


quarantineMetaPath :: FilePath -> UUID -> FilePath
quarantineMetaPath root objectId = quarantineDir root </> (UUID.toString objectId <> ".json")


attestationPath :: FilePath -> UUID -> FilePath
attestationPath root objectId = attestationsDir root </> (UUID.toString objectId <> ".owl")


maxObjectBytes :: Int
maxObjectBytes = 16 * 1024 * 1024


storeQuarantined :: FilePath -> UUID -> UUID -> ByteString -> Maybe QuarantineReason -> IO ()
storeQuarantined root from objectId bytes reason = do
    now <- getCurrentTime
    writeDurably root True (quarantinePath root objectId) (LBS.fromStrict bytes)
    writeMeta root (Quarantined objectId (Just from) reason (Just now))


writeMeta :: FilePath -> Quarantined -> IO ()
writeMeta root q =
    writeDurably root True (quarantineMetaPath root (quarantinedObject q))
        $ Aeson.encode
        $ object
            [ "object" .= quarantinedObject q
            , "from" .= quarantinedFrom q
            , "reason" .= fmap show (quarantinedReason q)
            , "at" .= quarantinedAt q
            ]


listQuarantine :: FilePath -> IO [Quarantined]
listQuarantine root = do
    exists <- doesDirectoryExist (quarantineDir root)
    if not exists
        then pure []
        else do
            files <- listDirectory (quarantineDir root)
            let
                ids =
                    sort
                        [ objectId
                        | file <- files
                        , takeExtension file == ".owl"
                        , Just objectId <- [UUID.fromString (dropExtension (takeFileName file))]
                        ]
            forM ids \objectId -> do
                meta <- readMeta root objectId
                pure (fromMaybe (Quarantined objectId Nothing Nothing Nothing) meta)


readMeta :: FilePath -> UUID -> IO (Maybe Quarantined)
readMeta root objectId = do
    exists <- doesFileExist (quarantineMetaPath root objectId)
    if not exists
        then pure Nothing
        else do
            bytes <- readStrict (quarantineMetaPath root objectId)
            pure case Aeson.eitherDecodeStrict bytes of
                Left _ -> Nothing
                Right value -> AesonTypes.parseMaybe parseMeta value
    where
        parseMeta = Aeson.withObject "quarantine" \o ->
            Quarantined
                <$> o .: "object"
                <*> o .: "from"
                <*> (fmap (>>= readReason) (o .: "reason"))
                <*> o .: "at"
        readReason text = lookup text [(show r, r) | r <- allReasons]
        allReasons =
            [ Malformed
            , UnsupportedVersion
            , ForeignRepository
            , Undecryptable
            , AwaitingKey
            , NonCanonical
            , InvalidSignature
            , RevokedPeer
            , Unauthorized
            , SchemaViolation
            , DagViolation
            , EquivocationReason
            , DomainViolation
            , DanglingReference
            , AwaitingParent
            , AwaitingMembership
            , AwaitingRedaction
            ]


-- | Quarantine の項目を捨てる。Equivocation の証拠は、明示的に強制しない限り残す（9.11.6）。
discardQuarantine :: FilePath -> UUID -> Bool -> IO Bool
discardQuarantine root objectId force = do
    items <- listQuarantine root
    case filter ((== objectId) . quarantinedObject) items of
        [] -> pure False
        q : _
            | quarantinedReason q == Just EquivocationReason && not force -> pure False
            | otherwise -> do
                removeIfExists (quarantinePath root objectId)
                removeIfExists (quarantineMetaPath root objectId)
                pure True
    where
        removeIfExists file = do
            exists <- doesFileExist file
            when exists (removeFile file)
