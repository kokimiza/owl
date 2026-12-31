{-# LANGUAGE MultiWayIf #-}

-- | バックアップのファイルの扱い。
module Infrastructure.Backup.File
    ( withStaging
    , claimDirectory
    , copyBook
    , copyRecordBook
    , measuredFile
    , copyWritable
    , manifestFile
    , manifestPeers
    , filesBelow
    , recordParts
    , isLink
    , guardedIO
    )
where

import Control.Exception (IOException, mask, onException, try, tryJust)
import Control.Monad (filterM, forM, guard, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( copyFile
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , getPermissions
    , listDirectory
    , pathIsSymbolicLink
    , removeDirectoryRecursive
    , setOwnerWritable
    , setPermissions
    , writable
    )
import System.FilePath
    ( dropExtension
    , makeRelative
    , takeDirectory
    , takeExtension
    , takeFileName
    , (</>)
    )
import System.IO.Error (isAlreadyExistsError)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Digest (ObjectHash, TxDigest, sha256)
import Domain.Shared.Id (Id, Kind (KTx))
import Infrastructure.Backup.Catalog
import Infrastructure.Store.Identity (identityFile)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout (detailReason, manifestsDir, readStrict)
import Infrastructure.Store.Pack (decodePack)
import Infrastructure.Store.Tx (StoredBook (..), storedObjectFiles)


{- | 作業用のフォルダを排他的に作ってから @body@ を実行し、@body@ が失敗したら（'Left'・例外・非同期例外）
そのフォルダを消す。既にあれば、利用者のものかもしれないので消さずに 'TargetExists' で断る
（確かめてから作るのではなく、作ることで確かめるので、間に別のものが作られても取り違えない）。
@body@ には、フォルダを確定先へ移した直後に呼ぶ @disown@ を渡す。以後、同じパスに別のフォルダが
作られても消さない（作った時点で所有し、移した時点で手放す、という状態を 'IORef' で持つ）。
これはこの処理の中の所有の区別で、作業中に第三者がフォルダ自体を差し替えた場合までは見分けない。
-}
withStaging :: FilePath -> (IO () -> ExceptT BackupError IO a) -> ExceptT BackupError IO a
withStaging staging body = ExceptT $ mask \restore -> do
    claimed <- claimDirectory staging
    case claimed of
        Left e -> pure (Left e)
        Right () -> do
            owned <- newIORef True
            let
                -- 片付けの失敗で元の失敗を隠さない（残ったフォルダは、次の復元が TargetExists で知らせる）
                discard = do
                    mine <- readIORef owned
                    when mine (void (try @IOException (removeDirectoryRecursive staging)))
            result <- restore (runExceptT (body (writeIORef owned False))) `onException` discard
            when (isLeft result) discard
            pure result


-- | フォルダを新しく作る。既にあれば（フォルダでもファイルでも）作らずに 'TargetExists'。
claimDirectory :: FilePath -> IO (Either BackupError ())
claimDirectory path = do
    createDirectoryIfMissing True (takeDirectory path)
    made <- tryJust (guard . isAlreadyExistsError) (createDirectory path)
    pure (first (const (TargetExists path)) made)


-- * 内部


-- | @owl.toml@ と @store/@ を複製し、目録を作る。
copyBook :: FilePath -> FilePath -> BookId -> UTCTime -> StoredBook -> IO Catalog
copyBook book target repository now stored = do
    createDirectoryIfMissing True target
    copyWritable (identityFile book) (identityFile target)
    -- 検証した読込が読んだファイルだけを複製する（読んだ後に増えたものや、読めないものを持ち込まない）
    copiedObjects <- forM (storedObjectFiles stored) \f -> do
        let
            to = target </> makeRelative book f
        copyOnce f to
        bytes <- readStrict to
        case UUID.fromString (dropExtension (takeFileName f)) of
            Just o | takeExtension f == ".owl" -> pure [(o, bytes)]
            _ -> either (ioError . userError . ((f <> "：") <>)) pure (decodePack bytes)
    peers <- manifestPeers book
    copiedManifests <- forM peers \p -> (p,) <$> copied True (manifestFile book p) (manifestFile target p)
    recoveryExists <- doesFileExist (recoveryFile book)
    recovery <-
        if recoveryExists
            then Just <$> copied True (recoveryFile book) (recoveryFile target)
            else pure Nothing
    pure
        Catalog {
            catalogFormat = 2
            , catalogRepository = repository
            , catalogCreatedAt = now
            , -- ばらのファイルは一覧の先頭にあり、同じ ID の Pack の中のものより優先する
              catalogObjects =
                Map.fromListWith (\_ first' -> first') [(o, measured bytes) | (o, bytes) <- concat copiedObjects]
            , catalogManifests = Map.fromList copiedManifests
            , catalogRecovery = recovery
            , catalogFiles = Map.empty
            , catalogTips = tipsOf stored
            , catalogTxCount = Map.size (storedTxs stored)
            }
    where
        copied replace from to = do
            (if replace then copyOver else copyOnce) from to
            measured <$> readStrict to
        -- 保存オブジェクトと Pack は変わらないので、既にあれば複製しない。Manifest は置き換える
        copyOnce from to = do
            present <- doesFileExist to
            unless present (copyOver from to)
        copyOver from to = do
            createDirectoryIfMissing True (takeDirectory to)
            copyWritable from to
        measured bytes = (sha256 bytes, BS.length bytes)


{- | ファイルを複製し、書ける状態にする（読み取り専用の媒体のバックアップから復元しても、帳簿に書けるように）。
ディスクへの同期は、すべて書いた後に 'syncTree' でまとめて行う。
-}
copyWritable :: FilePath -> FilePath -> IO ()
copyWritable from to = do
    linked <- pathIsSymbolicLink from
    when linked (fail "バックアップ対象がリンクです")
    copyFile from to
    permissions <- getPermissions to
    unless (writable permissions) (setPermissions to (setOwnerWritable True permissions))


manifestFile :: FilePath -> UUID -> FilePath
manifestFile root peer = manifestsDir root </> (UUID.toString peer <> ".owl")


manifestPeers :: FilePath -> IO [UUID]
manifestPeers root = do
    exists <- doesDirectoryExist (manifestsDir root)
    names <- if exists then listDirectory (manifestsDir root) else pure []
    pure
        [p | n <- names, Just p <- [UUID.fromString (takeWhile (/= '.') n)], n == UUID.toString p <> ".owl"]


-- | @dir@ の下のファイル。リンクは辿らず、それ自体を返す（照合で 'LinkedFile' にする）。
filesBelow :: FilePath -> IO [FilePath]
filesBelow = filesMatching (const True)


-- | 正本とともに渡すものだけを選ぶ（FR-EYR-124、eyrie 設計書 4.2）。
recordParts :: [FilePath]
recordParts = ["record.json", "commits", "packs", "witnesses", "attached"]


filesMatching :: (FilePath -> Bool) -> FilePath -> IO [FilePath]
filesMatching include dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then pure []
        else do
            entries <- map (dir </>) . filter include <$> listDirectory dir
            links <- filterM isLink entries
            let
                plain = filter (`notElem` links) entries
            files <- filterM doesFileExist plain
            dirs <- filterM doesDirectoryExist plain
            ((links <> files) <>) . concat <$> traverse filesBelow dirs


isLink :: FilePath -> IO Bool
isLink path = either (const False) id <$> try @IOException (pathIsSymbolicLink path)


guardedIO :: IO (Either BackupError a) -> IO (Either BackupError a)
guardedIO action = either (Left . BackupFailed . detailReason . show) id <$> try @IOException action


{- | @owl.toml@ と @record/@ の正本を複製し、形式 3 の目録を作る。
付帯物（復旧用の封筒・証言）も記録の一部なので含める。仮想帳簿は @.owl/@ の下なので含めない。
-}
copyRecordBook
    :: FilePath
    -> FilePath
    -> BookId
    -> UTCTime
    -> Map (Id 'KTx) TxDigest
    -> Int
    -> IO Catalog
copyRecordBook book target repository now tips txCount = do
    createDirectoryIfMissing True target
    copyWritable (identityFile book) (identityFile target)
    files <- filesMatching (`elem` recordParts) (book </> "record")
    copied <- forM files \f -> do
        let
            relative = makeRelative book f
            to = target </> relative
        createDirectoryIfMissing True (takeDirectory to)
        copyWritable f to
        (relative,) . measured <$> readStrict to
    pure
        Catalog {
            catalogFormat = backupFormat
            , catalogRepository = repository
            , catalogCreatedAt = now
            , catalogObjects = Map.empty
            , catalogManifests = Map.empty
            , catalogRecovery = Nothing
            , catalogFiles = Map.fromList copied
            , catalogTips = tips
            , catalogTxCount = txCount
            }
    where
        measured bytes = (sha256 bytes, BS.length bytes)


-- | ファイルのハッシュと大きさ。照合と、複製の前後の比較に使う。
measuredFile :: FilePath -> IO (ObjectHash, Int)
measuredFile file = (\bytes -> (sha256 bytes, BS.length bytes)) <$> readStrict file
