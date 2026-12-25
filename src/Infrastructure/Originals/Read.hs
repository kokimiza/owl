-- | 記録した場所からの原本の読込。
module Infrastructure.Originals.Read
    ( checkOriginals
    , readLocation
    , readDiscovered
    , readS3Location
    , copyChecked
    , readLocalOriginal
    )
where

import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf)
import Data.Text (Text)
import System.Directory (canonicalizePath, doesDirectoryExist, pathIsSymbolicLink)
import System.FilePath (pathSeparator)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Book (bookEvidence, bookStorage)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Provider
import Infrastructure.Storage.Local
import Infrastructure.Storage.Nas (checkMarker)
import Infrastructure.Storage.S3 (getObject)
import Infrastructure.Storage.Sealed (openOriginal)
import Infrastructure.Store.BookKey (evidenceKeyAt, openLocator)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


checkOriginals :: OpenBook -> FilePath -> IO (Either StorageError [(E.EvidenceId, E.ArtifactId)])
checkOriginals b disk = storageIO (orphans disk (bookEvidence (openedState b)))


readLocation
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> S.StorageLocation
    -> IO (Either StorageError BS.ByteString)
readLocation b disk local location = case S.findStorage (S.locationStorage input) (bookStorage (openedState b)) of
    Just provider
        | not (S.supportsAny [S.ReadObject] provider) ->
            pure (Left (UnsupportedOperation S.ReadObject))
        | S.providerType (S.storageInput provider) == S.ObjectStorage ->
            readS3Location b provider e a
        | S.providerType (S.storageInput provider) == S.NetworkFilesystem -> do
            -- マウント先が登録済みの共有か、マーカーで確かめてから読む。
            mounted <- checkMarker disk (S.identity (S.storageInput provider))
            if mounted then readChecked else pure (Left ProviderUnreachable)
        | Right actual <- local
        , S.identity actual == S.identity (S.storageInput provider) ->
            readChecked
    _ -> pure (Left ProviderUnreachable)
    where
        input = S.locationInput location
        e = S.locationEvidence input
        a = S.locationArtifact input
        readChecked = do
            opened <- openLocator b (S.locationLocator input)
            case opened >>= either (const Nothing) Just . TE.decodeUtf8' of
                Just locator
                    | locator == T.pack (objectName e a) -> readOriginal disk e a
                    | safeRelativeLocator locator -> readDiscovered disk locator
                _ -> pure (Left ProviderFailure)


-- | 発見した所在のファイルを読む。保存先の外へ出るシンボリックリンクは読まない。
readDiscovered :: FilePath -> Text -> IO (Either StorageError BS.ByteString)
readDiscovered disk locator = do
    online <- doesDirectoryExist disk
    if not online
        then pure (Left ProviderUnreachable)
        else storageIO do
            root <- canonicalizePath disk
            let
                path = locatedPath disk locator
            link <- pathIsSymbolicLink path
            when link (fail "symbolic link")
            actual <- canonicalizePath path
            when (not (root `isPathPrefixOf` actual)) (fail "outside storage")
            BS.readFile actual
    where
        isPathPrefixOf root path =
            root == path || (root <> [pathSeparator]) `isPrefixOf` path


-- | S3 互換にある原本を読む。復号できなければ失敗として返す（平文として扱わない）。
readS3Location
    :: OpenBook
    -> S.StorageProvider
    -> E.EvidenceId
    -> E.ArtifactId
    -> IO (Either StorageError BS.ByteString)
readS3Location b provider evidenceId artifact = runExceptT do
    sealed <- ExceptT $ withS3 b provider \transport config credentials now ->
        getObject transport config credentials now (T.pack (objectName evidenceId artifact))
    liftIO (openOriginal (evidenceKeyAt b) evidenceId artifact sealed)
        >>= maybe (throwError BadHash) pure


copyChecked
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> FilePath
    -> E.Evidence
    -> [S.StorageLocation]
    -> IO (Either StorageError ())
copyChecked b disk local target e = go ObjectMissing
    where
        go reason [] = pure (Left reason)
        go reason (l : ls) =
            readLocation b disk local l >>= \case
                Left err -> go (reasonFor err) ls
                Right bytes
                    | E.hashContent bytes /= E.contentHash e -> go BadHash ls
                    | otherwise -> do
                        saved <- storageIO (BS.writeFile target bytes >> BS.readFile target)
                        pure do
                            actual <- saved
                            unless (E.hashContent actual == E.contentHash e) (Left BadHash)
            where
                reasonFor err
                    | reason == BadHash = BadHash
                    | otherwise = err


-- | 自端末の保存先にある原本を読む（他の端末への提供用、9.11.8）。
readLocalOriginal :: OpenBook -> FilePath -> E.EvidenceId -> IO (Maybe BS.ByteString)
readLocalOriginal b disk evidenceId =
    case E.findEvidence evidenceId (bookEvidence (openedState b)) of
        Nothing -> pure Nothing
        Just evidence -> do
            local <- localInput disk
            let
                go [] = pure Nothing
                go (location : rest) =
                    readLocation b disk local location >>= \case
                        Right bytes
                            | E.hashContent bytes == E.contentHash evidence -> pure (Just bytes)
                        _ -> go rest
            go (locationsOf b evidence)
