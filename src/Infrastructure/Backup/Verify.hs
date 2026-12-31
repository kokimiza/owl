{-# LANGUAGE MultiWayIf #-}

-- | バックアップの検証。
module Infrastructure.Backup.Verify
    ( verifyBackup
    , verifyPresent
    )
where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.Bifunctor (first)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, splitDirectories, (</>))

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Shared.Digest (sha256)
import Infrastructure.Backup.Catalog
import Infrastructure.Backup.File
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout (StoreReason (..), detailReason, readStrict, storeDir)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Pack (decodePack, packFiles)


-- | 目録と中身を照合する（鍵は要らない）。照合した保存オブジェクトの数を返す。
verifyBackup :: FilePath -> IO (Either BackupError Int)
verifyBackup dir = guardedIO do
    present <- doesFileExist (backupManifestFile dir)
    if not present
        then pure (Left (NotABackup dir BackupManifestMissing))
        else verifyPresent dir


verifyPresent :: FilePath -> IO (Either BackupError Int)
verifyPresent dir = do
    raw <- try @IOException (readStrict (backupManifestFile dir))
    case first show raw >>= parseBackup of
        Left reason -> pure (Left (NotABackup dir (detailReason reason)))
        Right (_, catalog, _)
            | catalogFormat catalog >= 3 -> verifyRecord dir catalog
            | otherwise -> verifyStored dir catalog


verifyStored :: FilePath -> Catalog -> IO (Either BackupError Int)
verifyStored dir catalog = do
    identity <- loadIdentity dir
    packs <- packFiles dir
    unpacked <- forM packs \file -> (file,) . decodePack <$> readStrict file
    let
        -- Pack の中のオブジェクト：同じ ID が二つの Pack にあれば、どちらも照合する
        packed =
            Map.fromListWith
                (<>)
                [(o, [(file, bytes)]) | (file, Right entries) <- unpacked, (o, bytes) <- entries]
        checkObject o expected = do
            loose <- doesFileExist (objectPath dir o)
            case Map.lookup o packed of
                Just copies | not loose -> pure [AlteredFile file | (file, bytes) <- copies, altered bytes expected]
                _ -> check (objectPath dir o) expected
    objects <- forM (Map.toList (catalogObjects catalog)) (uncurry checkObject)
    manifests <- forM (Map.toList (catalogManifests catalog)) \(p, expected) -> check (manifestFile dir p) expected
    recovery <- maybe (pure []) (check (recoveryFile dir)) (catalogRecovery catalog)
    present <- filesBelow (storeDir dir)
    linked <- filterM isLink (identityFile dir : backupManifestFile dir : present)
    let
        listed =
            Set.fromList $
                map (objectPath dir) (Map.keys (catalogObjects catalog))
                    <> [ file
                       | (file, content) <- unpacked
                       , all (all ((`Map.member` catalogObjects catalog) . fst)) content
                       ]
                    <> map (manifestFile dir) (Map.keys (catalogManifests catalog))
                    <> [recoveryFile dir | Just _ <- [catalogRecovery catalog]]
        unlisted = [UnlistedFile f | f <- present, f `Set.notMember` listed]
        stranger = [ForeignIdentity | identity /= Right (Just (catalogRepository catalog))]
        damage =
            map LinkedFile linked
                <> concat objects
                <> [AlteredFile file | (file, Left _) <- unpacked]
                <> concat manifests
                <> recovery
                <> unlisted
                <> stranger
    pure if null damage then Right (Map.size (catalogObjects catalog)) else Left (BackupDamaged damage)
    where
        check file (hash, size) = do
            exists <- doesFileExist file
            if not exists
                then pure [MissingFile file]
                else do
                    bytes <- readStrict file
                    pure [AlteredFile file | altered bytes (hash, size)]
        altered bytes (hash, size) = sha256 bytes /= hash || BS.length bytes /= size


{- | 形式 3：目録のファイル（@record/@ の下）だけを照合する。目録の外のパスは読まない。
鍵は要らない。照合したファイルの数を返す。
-}
verifyRecord :: FilePath -> Catalog -> IO (Either BackupError Int)
verifyRecord dir catalog = do
    links <- filterM isLink [identityFile dir, dir </> "record"]
    if null links
        then verifyRecordFiles dir catalog
        else pure (Left (BackupDamaged (map LinkedFile links)))


verifyRecordFiles :: FilePath -> Catalog -> IO (Either BackupError Int)
verifyRecordFiles dir catalog = do
    identity <- loadIdentity dir
    let
        listed = catalogFiles catalog
        safe path =
            not (isAbsolute path)
                && case splitDirectories path of
                    "record" : rest -> not (null rest) && all (`notElem` ["..", "."]) rest
                    _ -> False
        unsafe = [UnlistedFile (dir </> path) | path <- Map.keys listed, not (safe path)]
    -- 目録からパスを作って読む前に実際の配置と照合する。リンク先には入らない。
    present <- filesBelow (dir </> "record")
    linked <- filterM isLink (backupManifestFile dir : present)
    let
        ordinary = Set.fromList present `Set.difference` Set.fromList linked
    checked <- forM [(path, expected) | (path, expected) <- Map.toList listed, safe path] \(path, expected) -> do
        let
            file = dir </> path
        if Set.notMember file ordinary
            then pure [MissingFile file | file `notElem` linked]
            else do
                bytes <- readStrict file
                pure [AlteredFile file | sha256 bytes /= fst expected || BS.length bytes /= snd expected]
    let
        expectedFiles = Set.fromList [dir </> path | path <- Map.keys listed, safe path]
        unlisted = [UnlistedFile f | f <- present, f `Set.notMember` expectedFiles]
        stranger = [ForeignIdentity | identity /= Right (Just (catalogRepository catalog))]
        damage = unsafe <> map LinkedFile linked <> concat checked <> unlisted <> stranger
    pure if null damage then Right (Map.size listed) else Left (BackupDamaged damage)
