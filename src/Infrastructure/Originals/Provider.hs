-- | 保存先（ディスク・NAS・S3 互換）の登録と接続の設定。
module Infrastructure.Originals.Provider
    ( registerDisk
    , registerNas
    , registerS3
    , providerConfig
    , s3Credentials
    , s3ConfigOf
    , providerForDisk
    , withS3
    )
where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Time.Clock (UTCTime, getCurrentTime)
import System.Directory (canonicalizePath, createDirectoryIfMissing)

import Data.ByteArray qualified as BA
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Storage.RegisterStorage (registerStorage)
import Application.Port.Storage.RegisterStorage (RegisterStorageRequest (..))
import Domain.Book (bookStorage)
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore (readCredential, writeCredential)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Storage.Local
import Infrastructure.Storage.Nas (NasProtocol, checkMarker, nasInput, writeMarker)
import Infrastructure.Storage.Registry
    ( ProviderConfig (..)
    , loadProviderConfigs
    , saveProviderConfig
    )
import Infrastructure.Storage.S3
    ( S3Config
    , S3Credentials
    , S3Transport
    , decodeCredentials
    , encodeCredentials
    , httpTransport
    , s3Identity
    , s3Input
    )

import Domain.Storage qualified as S


registerDisk
    :: OpenBook -> S.ProviderType -> FilePath -> IO (Either OriginalError (OpenBook, S.StorageId))
registerDisk b kind disk = runExceptT do
    unless
        (kind `elem` [S.LocalFilesystem, S.ExternalDisk])
        (throwError (StorageProblem (UnsupportedOperation S.WriteObject)))
    storage (storageIO (createDirectoryIfMissing True disk))
    input <- storage (localInput disk)
    let
        request = RegisterStorageRequest input {S.providerType = kind}
    commit (runUseCase b \env st -> registerStorage env st request)


{- | NAS（SMB・NFS）を登録する（9.12.1）。マウント済みのフォルダに識別マーカーを置き、
接続設定は端末ローカルに保存する。マウントされていないフォルダは作らない。
-}
registerNas
    :: OpenBook
    -> NasProtocol
    -> T.Text
    -> T.Text
    -> FilePath
    -> IO (Either OriginalError (OpenBook, S.StorageId))
registerNas b protocol server share mount = runExceptT do
    input <- either (const (throwError BadStorageConfig)) pure (nasInput protocol server share)
    storage (writeMarker mount (S.identity input))
    saved <-
        liftIO
            ( saveProviderConfig
                (openedRoot b)
                (S.identity input)
                (NasProviderConfig protocol server share mount)
            )
    either (throwError . StorageProblem) pure saved
    commit (runUseCase b \env st -> registerStorage env st (RegisterStorageRequest input))


{- | S3 互換を登録する（9.12.1）。認証情報は OS の資格情報ストアへ、
接続設定は端末ローカルへ保存する。正本には識別情報だけが記録される。
-}
registerS3
    :: OpenBook
    -> S3Config
    -> S3Credentials
    -> IO (Either OriginalError (OpenBook, S.StorageId))
registerS3 b config credentials = runExceptT do
    repository <- maybe (throwError BadStorageConfig) pure (openedRepository b)
    let
        identity = s3Identity config
    stored <-
        liftIO
            ( writeCredential
                (openedKeys b)
                (unId repository)
                (openedPeer b)
                ("storage/" <> T.unpack (S.storageIdentityText identity))
                (BA.convert (encodeCredentials credentials))
            )
    either (const (throwError BadStorageConfig)) pure stored
    saved <-
        liftIO (saveProviderConfig (openedRoot b) identity (S3ProviderConfig config))
    either (throwError . StorageProblem) pure saved
    commit
        ( runUseCase b \env st ->
            registerStorage env st (RegisterStorageRequest (s3Input config))
        )
    where
        unId (Id uuid) = uuid


-- | 登録済み保存先の接続設定（端末ローカル）。
providerConfig :: OpenBook -> S.StorageProvider -> IO (Either StorageError (Maybe ProviderConfig))
providerConfig b provider = do
    loaded <- loadProviderConfigs (openedRoot b)
    pure
        ( fmap
            (Map.lookup (S.storageIdentityText (S.identity (S.storageInput provider))))
            loaded
        )


-- | S3 の認証情報を OS の資格情報ストアから読む。なければ 'Nothing'。
s3Credentials :: OpenBook -> S.StorageIdentity -> IO (Maybe S3Credentials)
s3Credentials b identity = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repository) -> do
        stored <-
            readCredential
                (openedKeys b)
                repository
                (openedPeer b)
                ("storage/" <> T.unpack (S.storageIdentityText identity))
        pure case stored of
            Right (Just bytes) -> decodeCredentials (BA.convert bytes)
            _ -> Nothing


s3ConfigOf :: OpenBook -> S.StorageProvider -> Operation S3Config
s3ConfigOf b provider = do
    loaded <- liftIO (providerConfig b provider)
    case loaded of
        Right (Just (S3ProviderConfig config)) -> pure config
        _ -> throwError BadStorageConfig


{- | 取込先フォルダの保存先。登録済み NAS のマウント先ならその保存先とし
（マーカーも確かめる）、そうでなければローカルとして識別する。
NAS のマウント先をローカルディスクとして記録しないため。
-}
providerForDisk :: OpenBook -> FilePath -> Operation S.StorageInput
providerForDisk b disk = do
    loaded <- liftIO (loadProviderConfigs (openedRoot b))
    configs <- either (throwError . StorageProblem) pure loaded
    canonical <- storage (storageIO (canonicalizePath disk))
    found <- liftIO (traverse (matchNas canonical) (Map.elems configs))
    case [input | Just input <- found] of
        input : _ -> pure input
        [] -> storage (localInput disk)
    where
        matchNas canonical = \case
            NasProviderConfig protocol server share mount -> do
                mountCanonical <-
                    either (const Nothing) Just
                        <$> storageIO (canonicalizePath mount)
                case nasInput protocol server share of
                    Right input
                        | mountCanonical == Just canonical
                        , any
                            (\provider -> S.identity (S.storageInput provider) == S.identity input)
                            (S.findAllStorage (bookStorage (openedState b))) -> do
                            mounted <- checkMarker disk (S.identity input)
                            pure (if mounted then Just input else Nothing)
                    _ -> pure Nothing
            S3ProviderConfig _ -> pure Nothing


-- | S3 互換の保存先に、設定と認証情報をそろえて一つの操作をする。
withS3
    :: OpenBook
    -> S.StorageProvider
    -> (S3Transport -> S3Config -> S3Credentials -> UTCTime -> IO (Either StorageError a))
    -> IO (Either StorageError a)
withS3 b provider run = runExceptT do
    loaded <- liftIO (providerConfig b provider)
    config <- case loaded of
        Right (Just (S3ProviderConfig config)) -> pure config
        _ -> throwError ProviderUnreachable
    credentials <-
        liftIO (s3Credentials b (S.identity (S.storageInput provider)))
            >>= maybe (throwError PermissionDenied) pure
    transport <- ExceptT (httpTransport config)
    ExceptT (getCurrentTime >>= run transport config credentials)
