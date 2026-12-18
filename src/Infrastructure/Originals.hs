-- | 原本の取込・照合・提示の IO。正本への更新は必ず runUseCase を通す。
module Infrastructure.Originals
    ( OriginalError (..)
    , StorageError (..)
    , Search (..)
    , IndexStatus (..)
    , registerDisk
    , importOriginal
    , searchOriginals
    , rebuildIndex
    , verifyOriginals
    , verifySelected
    , exportOriginals
    , checkOriginals
    , defaultDisk
    , readLocalOriginal
    , recordFetchedOriginalFile
    )
where

import Control.Monad (forM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Maybe (isJust, isNothing)
import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime)
import System.Directory (createDirectory, createDirectoryIfMissing)
import System.FilePath (takeExtension, takeFileName, (</>))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Csv qualified as Csv
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Application.Command.Compliance.RecordInspectionExport
import Application.Command.Evidence.ImportOriginal
import Application.Command.Storage.RecordFetchedOriginal (recordFetchedOriginal)
import Application.Command.Storage.RegisterStorage (registerStorage)
import Application.Command.Storage.VerifyOriginal
import Application.Port.Compliance.RecordInspectionExport
import Application.Port.Evidence.ImportOriginal
import Application.Port.Storage.RecordFetchedOriginal
import Application.Port.Storage.RegisterStorage (RegisterStorageRequest (..))
import Application.Port.Storage.VerifyOriginal
import Domain.Book (bookEvidence, bookStorage)
import Domain.Shared.DateRange (mkDateRange)
import Infrastructure.IdGen (generateId)
import Infrastructure.OpenBook.Session
import Infrastructure.Storage.Local
import Infrastructure.Store.BookKey (currentDataKey, sealLocator, validLocator)
import Infrastructure.Store.SearchIndex
import Query.Compliance.InspectionExport
import Query.EvidenceSearch

import Domain.Evidence qualified as E
import Domain.Storage qualified as S


data OriginalError
    = StorageProblem StorageError
    | CommitFailed Failure
    | KeyUnavailable
    | AlreadyRegistered E.EvidenceId
    | InvalidPeriod
    | OutputMismatch
    | NoLocation
    deriving stock (Eq, Show)


type Operation = ExceptT OriginalError IO


defaultDisk :: OpenBook -> FilePath
defaultDisk b = openedRoot b </> "originals"


storage :: IO (Either StorageError a) -> Operation a
storage = withExceptT StorageProblem . ExceptT


commit :: IO (Either Failure a) -> Operation a
commit = withExceptT CommitFailed . ExceptT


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


importOriginal
    :: OpenBook
    -> FilePath
    -> FilePath
    -> E.DocumentFields
    -> IO (Either OriginalError (OpenBook, E.EvidenceId))
importOriginal b disk file fields = runExceptT do
    bytes <- storage (storageIO (BS.readFile file))
    let
        hash = E.hashContent bytes
        evidence = bookEvidence (openedState b)
    case E.findEvidenceByHash hash evidence of
        Just existing -> throwError (AlreadyRegistered (E.evidenceId existing))
        Nothing -> pure ()
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- storage (localInput disk)
    candidates <- storage (storageIO (orphans disk evidence))
    reused <- liftIO (findIntact hash candidates)
    (e, a) <- maybe (liftIO ((,) <$> generateId <*> generateId)) pure reused
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName e a))))
            >>= maybe (throwError KeyUnavailable) pure
    when (isNothing reused) (storage (writeOriginal disk e a bytes))
    now <- liftIO getCurrentTime
    let
        acquisition = E.Acquisition E.ElectronicTransaction now (openedActor b) Nothing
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
                (E.OtherBusinessDocument "electronic")
                Nothing
    commit
        ( runUseCase b \env st -> acquireOriginal env st (ImportOriginalRequest e input fields provider locator)
        )
    where
        findIntact _ [] = pure Nothing
        findIntact hash (pair@(e, a) : rest) = do
            content <- readOriginal disk e a
            if fmap E.hashContent content == Right hash then pure (Just pair) else findIntact hash rest


checkOriginals :: OpenBook -> FilePath -> IO (Either StorageError [(E.EvidenceId, E.ArtifactId)])
checkOriginals b disk = storageIO (orphans disk (bookEvidence (openedState b)))


locationsOf :: OpenBook -> E.Evidence -> [S.StorageLocation]
locationsOf b e = S.findActiveLocationsOf (E.evidenceId e) (bookStorage (openedState b))


readLocation
    :: OpenBook
    -> FilePath
    -> Either StorageError S.StorageInput
    -> S.StorageLocation
    -> IO (Either StorageError BS.ByteString)
readLocation b disk local location = case S.findStorage (S.locationStorage input) (bookStorage (openedState b)) of
    Just provider
        | not (S.supportsAny [S.ReadObject] provider) -> pure (Left (UnsupportedOperation S.ReadObject))
        | Right actual <- local
        , S.identity actual == S.identity (S.storageInput provider) -> do
            let
                e = S.locationEvidence input
                a = S.locationArtifact input
            verified <- validLocator b (S.locationLocator input) (TE.encodeUtf8 (T.pack (objectName e a)))
            if verified then readOriginal disk e a else pure (Left ProviderFailure)
    _ -> pure (Left ProviderUnreachable)
    where
        input = S.locationInput location


verifyOriginals
    :: OpenBook -> FilePath -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifyOriginals b disk = verifySelected b disk Nothing Nothing (\_ _ -> pure ())


verifySelected
    :: OpenBook
    -> FilePath
    -> Maybe E.EvidenceId
    -> Maybe S.StorageId
    -> (E.EvidenceId -> S.VerificationResult -> IO ())
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
verifySelected b disk wanted provider progress = runExceptT do
    local <- liftIO (localInput disk)
    let
        tasks =
            [ (e, l)
            | e <- E.findAllEvidence (bookEvidence (openedState b))
            , all (== E.evidenceId e) wanted
            , l <- locationsOf b e
            , all (== S.locationStorage (S.locationInput l)) provider
            ]
    when (null tasks) (throwError NoLocation)
    let
        go session results [] = pure (session, reverse results)
        go session results ((e, l) : rest) = do
            bytes <- liftIO (readLocation session disk local l)
            let
                request =
                    VerifyOriginalRequest (S.locationId l) (E.contentHash e) (first asResult (E.hashContent <$> bytes))
            (saved, result) <- commit (runUseCase session \env st -> verifyOriginal env st request)
            liftIO (progress (E.evidenceId e) result)
            go saved (result : results) rest
    go b [] tasks


exportOriginals
    :: OpenBook
    -> FilePath
    -> Day
    -> Day
    -> FilePath
    -> IO (Either OriginalError (OpenBook, [S.VerificationResult]))
exportOriginals b disk start end out = runExceptT do
    period <- maybe (throwError InvalidPeriod) pure (mkDateRange start end)
    let
        state = openedState b
        rows = inspectionRows period state
    storage (storageIO (createDirectory out >> createDirectory (out </> "originals")))
    local <- liftIO (localInput disk)
    entries <- forM rows \row -> do
        let
            e = original row
            locations = locationsOf b e
            sources = map (S.locationStorage . S.locationInput) locations
            name = objectName (E.evidenceId e) (E.artifactId (E.originalArtifact e))
        outcome <-
            if isNothing (transactionDay row)
                then pure (Left (S.NotPerformed "UnconfirmedDate"))
                else liftIO do
                    result <- copyChecked b disk local (out </> "originals" </> name) e locations
                    pure (first asResult result)
        let
            path = either (const "") (const ("originals/" <> T.pack name)) outcome
            result = case outcome of
                Left problem -> problem
                Right ()
                    | isJust (amount row) && isJust (counterparty row) -> S.Passed
                    | otherwise -> S.NotPerformed "IncompleteFields"
        pure ((E.evidenceId e, result), InspectionRow row sources path result)
    let
        table = map snd entries
        results = map fst entries
        csv = LBS.toStrict (Csv.encode (columns : map (values period) table))
    saveChecked (out </> "index.csv") csv
    saveChecked (out </> "index.txt") (TE.encodeUtf8 (printable period table))
    case NE.nonEmpty results of
        Nothing -> pure (b, [])
        Just items -> do
            (saved, ()) <-
                commit (runUseCase b \env st -> recordInspectionExport env st (InspectionRequest period items))
            pure (saved, map snd results)
    where
        saveChecked path bytes = do
            actual <- storage (storageIO (BS.writeFile path bytes >> BS.readFile path))
            unless (actual == bytes) (throwError OutputMismatch)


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


{- | 取得した原本を自端末の保存先に書き、所在と検証を同じ Tx で記録する（9.11.8）。
ハッシュが一致しなければ保存せず、失敗を返す。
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
    unless (observed == E.contentHash evidence) (throwError OutputMismatch)
    key <- liftIO (currentDataKey b) >>= maybe (throwError KeyUnavailable) pure
    storage (storageIO (createDirectoryIfMissing True disk))
    provider <- storage (localInput disk)
    let
        artifact = E.artifactId (E.originalArtifact evidence)
    locator <-
        liftIO (sealLocator key (TE.encodeUtf8 (T.pack (objectName evidenceId artifact))))
            >>= maybe (throwError KeyUnavailable) pure
    storage (writeOriginal disk evidenceId artifact bytes)
    fst
        <$> commit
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
