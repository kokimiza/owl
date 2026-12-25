-- | 原本の取込と、見つけた・受け取った場所の記録。
module Infrastructure.Originals.Import
    ( putOriginalToS3
    , recordDiscoveredLocation
    , importOriginal
    , recordFetchedOriginalFile
    )
where

import Control.Monad (unless, when)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isNothing)
import Data.Time.Clock (getCurrentTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeExtension, takeFileName)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Evidence.ImportOriginal
import Application.Command.Storage.RecordDiscoveredOriginal (recordDiscoveredOriginal)
import Application.Command.Storage.RecordFetchedOriginal (recordFetchedOriginal)
import Application.Port.Evidence.ImportOriginal
import Application.Port.Storage.RecordDiscoveredOriginal
import Application.Port.Storage.RecordFetchedOriginal
import Domain.Actor (subjectNameIn)
import Domain.Book (bookActors, bookEvidence, bookStorage)
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
import Infrastructure.Originals.Operation
import Infrastructure.Originals.Provider
import Infrastructure.Originals.Read
import Infrastructure.Storage.Local
import Infrastructure.Storage.S3 (getObject, httpTransport, putObject)
import Infrastructure.Storage.Sealed (openOriginal, sealOriginal)
import Infrastructure.Store.BookKey (currentDataKey, currentEvidenceKey, evidenceKeyAt, sealLocator)

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


{- | 原本を S3 互換へ暗号化して置き、所在と検証を記録する（9.12.2）。
自端末の保存先にある原本だけを複製する（自動複製はしない。利用者の明示的な操作）。
-}
putOriginalToS3
    :: OpenBook
    -> FilePath
    -- ^ 自端末の保存先
    -> E.EvidenceId
    -> S.StorageId
    -> IO (Either OriginalError OpenBook)
putOriginalToS3 b disk evidenceId storageId = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    provider <-
        maybe
            (throwError BadStorageConfig)
            pure
            (S.findStorage storageId (bookStorage (openedState b)))
    unless
        (S.providerType (S.storageInput provider) == S.ObjectStorage)
        (throwError BadStorageConfig)
    unless
        (S.supportsAny [S.WriteObject] provider)
        (throwError (StorageProblem (UnsupportedOperation S.WriteObject)))
    config <- s3ConfigOf b provider
    credentials <-
        liftIO (s3Credentials b (S.identity (S.storageInput provider)))
            >>= maybe (throwError BadStorageConfig) pure
    bytes <-
        liftIO (readLocalOriginal b disk evidenceId)
            >>= maybe (throwError NoLocation) pure
    unless (E.hashContent bytes == E.contentHash evidence) (throwError OutputMismatch)
    eek <- liftIO (currentEvidenceKey b) >>= maybe (throwError KeyUnavailable) pure
    let
        artifact = E.artifactId (E.originalArtifact evidence)
        key = T.pack (objectName evidenceId artifact)
    sealed <-
        liftIO (sealOriginal eek evidenceId artifact bytes)
            >>= maybe (throwError KeyUnavailable) pure
    transport <- storage (httpTransport config)
    now <- liftIO getCurrentTime
    storage (putObject transport config credentials now key sealed)
    -- 置いたものを読み直して復号し、ハッシュを照合してから所在を記録する。
    fetched <- storage (getObject transport config credentials now key)
    opened <-
        liftIO (openOriginal (evidenceKeyAt b) evidenceId artifact fetched)
            >>= maybe (throwError OutputMismatch) pure
    unless (E.hashContent opened == E.contentHash evidence) (throwError OutputMismatch)
    recorded <- liftIO (recordDiscoveredLocation b evidenceId storageId key (E.hashContent opened))
    either throwError pure recorded


-- | 発見・複製した原本の所在と検証を記録する。既にその保存先に所在があれば記録しない。
recordDiscoveredLocation
    :: OpenBook
    -> E.EvidenceId
    -> S.StorageId
    -> T.Text
    -- ^ 保存先の中の場所（平文。暗号化して記録する）
    -> E.ContentHash
    -- ^ 観測したハッシュ
    -> IO (Either OriginalError OpenBook)
recordDiscoveredLocation b evidenceId storageId locator observed = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    let
        existing =
            [ l
            | l <- locationsOf b evidence
            , S.locationStorage (S.locationInput l) == storageId
            ]
    if not (null existing)
        then pure b
        else do
            key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
            sealed <-
                liftIO (sealLocator key (TE.encodeUtf8 locator))
                    >>= maybe (throwError KeyUnavailable) pure
            fst
                <$> commit
                    ( runUseCase b \env st ->
                        recordDiscoveredOriginal
                            env
                            st
                            ( RecordDiscoveredOriginalRequest
                                evidenceId
                                storageId
                                sealed
                                (subjectNameIn (bookActors (openedState b)) (openedActor b))
                                (E.contentHash evidence)
                                observed
                            )
                    )


importOriginal
    :: OpenBook
    -> FilePath
    -> FilePath
    -> E.DocumentKind
    -> E.DocumentFields
    -> IO (Either OriginalError (OpenBook, E.EvidenceId))
importOriginal b disk file kind fields = runExceptT do
    bytes <- storage (storageIO (BS.readFile file))
    let
        hash = E.hashContent bytes
        evidence = bookEvidence (openedState b)
    case E.findEvidenceByHash hash evidence of
        Just existing -> throwError (AlreadyRegistered (E.evidenceId existing))
        Nothing -> pure ()
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- providerForDisk b disk
    candidates <- storage (storageIO (orphans disk evidence))
    reused <- liftIO (findIntact hash candidates)
    (e, a) <- maybe (liftIO ((,) <$> generateId <*> generateId)) pure reused
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName e a))))
            >>= maybe (throwError KeyUnavailable) pure
    when (isNothing reused) (storage (writeOriginal disk e a bytes))
    now <- liftIO getCurrentTime
    let
        acquisition = E.Acquisition E.ElectronicTransaction now (openedActor b) Nothing Nothing
        media = case T.toLower (T.pack (takeExtension file)) of
            ".pdf" -> "application/pdf"
            ".csv" -> "text/csv"
            ".xml" -> "application/xml"
            ".eml" -> "message/rfc822"
            _ -> "application/octet-stream"
        input =
            E.EvidenceInput
                a
                hash
                (fromIntegral (BS.length bytes))
                media
                (T.pack (takeFileName file))
                acquisition
                kind
                Nothing
                Nothing
    commit
        ( runUseCase b \env st -> acquireOriginal env st (ImportOriginalRequest e input fields provider locator)
        )
    where
        findIntact _ [] = pure Nothing
        findIntact hash (pair@(e, a) : rest) = do
            content <- readOriginal disk e a
            if fmap E.hashContent content == Right hash then pure (Just pair) else findIntact hash rest


{- | 取得した原本を自端末の保存先に書き、所在と検証を同じ Tx で記録する（9.11.8）。
ハッシュが一致しなければ保存せず、所在と検証（Failed HashMismatch）を記録して失敗を返す。
-}
recordFetchedOriginalFile
    :: OpenBook
    -> FilePath
    -> E.EvidenceId
    -> T.Text
    -> BS.ByteString
    -> IO (Either OriginalError OpenBook)
recordFetchedOriginalFile b disk evidenceId custodian bytes = runExceptT do
    evidence <-
        maybe (throwError NoLocation) pure (E.findEvidence evidenceId (bookEvidence (openedState b)))
    let
        observed = E.hashContent bytes
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- providerForDisk b disk
    let
        artifact = E.artifactId (E.originalArtifact evidence)
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName evidenceId artifact))))
            >>= maybe (throwError KeyUnavailable) pure
    let
        record =
            commit
                ( runUseCase b \env st ->
                    recordFetchedOriginal
                        env
                        st
                        ( RecordFetchedOriginalRequest
                            evidenceId
                            provider
                            locator
                            custodian
                            (E.contentHash evidence)
                            observed
                        )
                )
    if observed == E.contentHash evidence
        then do
            storage (writeOriginal disk evidenceId artifact bytes)
            fst <$> record
        else do
            _ <- record
            throwError OutputMismatch
