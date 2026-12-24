{-# LANGUAGE MultiWayIf #-}

{- | バックアップと復元（設計書 9.14、NFR-BKP-001〜005、AC-091）。Git などの外部ツールを使わない。

@
\<帳簿のフォルダ名\>-\<日時\>.owlbak/
  owl.toml                帳簿の識別
  store/                  正本のすべてのオブジェクトと Manifest（保存したバイト列のまま）
  backup-manifest.json    目録（平文。秘密・会計データを含めない）
@

* 目録の 'ObjectHash'（@sha256/object/1@）と大きさで、鍵なしでバックアップの完全性を照合できる（'verifyBackup'）。
* 復元の照合は、目録に記録した正本の末端（Tx ID と 'TxDigest'）と件数を、復元した帳簿のものと比べる。
  末端の 'TxDigest' は親の 'TxDigest' の連鎖ですべての Tx を覆い、帳簿の状態は Tx から決定論的に再生されるので、
  一致すれば試算表・確定報告を含む会計の状態も一致する（NFR-BKP-004）。
* 原本（証憑）は含めない。保存先（Storage Provider）に置くもので、@--with-originals@ は原本を含むバックアップ形式に対応するまで 'OriginalsUnsupported' で断る（未対応の操作を成功として扱わない）。
* 端末ローカル領域（@.owl/@）・派生データ・秘密鍵は含めない。

目録そのものは平文だが、そのハッシュと末端を署名・暗号化した要約（@sealed@）を併記し、復元時に照合する。
-}
module Infrastructure.Backup
    ( BackupError (..)
    , BackupDamage (..)
    , BackupReport (..)
    , RestoreReport (..)
    , Restored (..)
    , backupFormat
    , backupManifestFile
    , backupBook
    , verifyBackup
    , restoreBook
    )
where

import Control.Exception (IOException, mask, mask_, onException, try, tryJust)
import Control.Monad (filterM, forM, guard, unless, void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.:), (.:?), (.=))
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.Either (isLeft)
import Data.Foldable (for_, toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( copyFile
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , makeAbsolute
    , pathIsSymbolicLink
    , removeDirectory
    , removeDirectoryRecursive
    , removeFile
    , renameDirectory
    )
import System.FilePath
    ( dropExtension
    , dropTrailingPathSeparator
    , makeRelative
    , takeDirectory
    , takeExtension
    , takeFileName
    , (</>)
    )
import System.IO.Error (isAlreadyExistsError)

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId, bookEvidence, lineageTips)
import Domain.Shared.Digest (ObjectHash, TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored, version)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeySlot (DataKey), KeyStore, readKey)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Initialize (recoveryFile)
import Infrastructure.Store.Layout
    ( StoreError
    , StoreReason (..)
    , detailReason
    , manifestsDir
    , readStrict
    , storeDir
    )
import Infrastructure.Store.Object (decodeObject, encodeObject, objectPath)
import Infrastructure.Store.Pack (decodePack, packFiles)
import Infrastructure.Store.Tx
    ( LoadReport
    , StoredBook (..)
    , StoredTx (..)
    , loadBook
    , storedObjectFiles
    , withConsistentBook
    )

import Domain.Evidence qualified as Evidence


data BackupError
    = -- | 帳簿を読めない（第 7 章の検証に通らない）。先に @owl check@ で直す
      BackupStore StoreError
    | -- | 帳簿のフォルダでない（@owl.toml@ がない）
      NotABook FilePath
    | -- | 原本を含むバックアップ形式には未対応
      OriginalsUnsupported
    | -- | 書き先が既にある（既存のバックアップ・帳簿を上書きしない。NFR-BKP-005）
      TargetExists FilePath
    | -- | バックアップの目録を読めない
      NotABackup FilePath StoreReason
    | -- | バックアップの中身が目録と合わない
      BackupDamaged [BackupDamage]
    | -- | 復元した帳簿が検証に通らない
      RestoredUnreadable StoreError
    | -- | ファイル操作の失敗（権限・容量など）
      BackupFailed StoreReason
    deriving stock (Eq, Show)


data BackupDamage
    = MissingFile FilePath
    | -- | ハッシュか大きさが目録と違う
      AlteredFile FilePath
    | -- | 目録にないファイル
      UnlistedFile FilePath
    | -- | シンボリックリンク・ジャンクション。バックアップの外を指しうるので辿らない
      LinkedFile FilePath
    | -- | @owl.toml@ の帳簿が目録の帳簿と違う
      ForeignIdentity
    deriving stock (Eq, Show)


data BackupReport = BackupReport {
    backupPath :: FilePath
    , backupObjects :: Int
    , backupTxCount :: Int
    , backupOriginalsLeft :: Int
    -- ^ 含めなかった原本（証憑）の数。保存先から別に保全する（NFR-BKP-002）
    }
    deriving stock (Eq, Show)


data RestoreReport = RestoreReport {
    restoredPath :: FilePath
    , restoredTxCount :: Int
    , restoredMatches :: Bool
    -- ^ 末端の 'TxDigest' と件数が、バックアップ時の正本と一致した
    , restoredReport :: LoadReport
    }
    deriving stock (Eq, Show)


{- | 復元の結果。鍵を持つ端末（構成員）は中身まで検証し、鍵をまだ持たない新しい端末は、
目録とハッシュの照合だけで複製を置く。中身は参加のときに受け取った鍵で確かめる（9.10.3）。
-}
data Restored
    = RestoredVerified RestoreReport
    | -- | 置いた場所と、照合したオブジェクトの数
      RestoredAwaitingKeys FilePath Int
    deriving stock (Eq, Show)


backupFormat :: Int
backupFormat = 2


backupManifestFile :: FilePath -> FilePath
backupManifestFile dir = dir </> "backup-manifest.json"


-- | 目録。
data Catalog = Catalog {
    catalogRepository :: BookId
    , catalogObjects :: Map UUID (ObjectHash, Int)
    , catalogManifests :: Map UUID (ObjectHash, Int)
    , catalogRecovery :: Maybe (ObjectHash, Int)
    , catalogTips :: Map (Id 'KTx) TxDigest
    , catalogTxCount :: Int
    }
    deriving stock Eq


{- | @dest@ の下に @<帳簿のフォルダ名>-<日時>.owlbak@ を作る。帳簿をすべて検証してから、一時フォルダに書き、
ディスクへ同期し（ファイルの複製は 'copyFile'）、目録を照合してから名前を変える。
-}
backupBook
    :: KeyStore -> FilePath -> UUID -> Bool -> FilePath -> UTCTime -> IO (Either BackupError BackupReport)
backupBook keys book peer withOriginals dest now
    | withOriginals = pure (Left OriginalsUnsupported)
    | otherwise = guardedIO do
        folder <- takeFileName . dropTrailingPathSeparator <$> makeAbsolute book
        let
            name = folder <> "-" <> formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now <> ".owlbak"
            final = dest </> name
            temporary = dest </> ("." <> name <> ".tmp")
        taken <- (||) <$> doesDirectoryExist final <*> doesFileExist final
        -- 中断で残った作業用のフォルダも、利用者のものかもしれないので消さずに断る
        staging <- (||) <$> doesDirectoryExist temporary <*> doesFileExist temporary
        if
            | taken -> pure (Left (TargetExists final))
            | staging -> pure (Left (TargetExists temporary))
            | otherwise -> do
                -- 検証した読込と、その様子の時点のファイルの複製を一組にする（複製の間に正本が書かれたら複製し直す）
                copiedBook <-
                    withConsistentBook keys book peer \stored -> case storedBookId stored of
                        Nothing -> pure Nothing
                        Just repository -> Just . (repository,stored,) <$> copyBook book temporary repository stored
                case copiedBook of
                    Left e -> pure (Left (BackupStore e))
                    Right Nothing -> pure (Left (NotABook book))
                    Right (Just (repository, stored, catalog)) -> do
                        objectId <- ($ 0) <$> newIdSupply
                        let
                            publicCatalog = encodeCatalog peer now catalog
                            signedSummary = encodeSummary peer publicCatalog catalog
                        sealed <-
                            encodeObject keys peer objectId repository "BackupSummary" (plainBody signedSummary)
                                >>= either fail pure
                        BS.writeFile
                            (backupManifestFile temporary)
                            ( LBS.toStrict
                                ( canonicalJson
                                    ( object
                                        ["catalog" .= publicCatalog, "sealed" .= TE.decodeUtf8 (convertToBase Base16 (LBS.toStrict sealed))]
                                    )
                                )
                            )
                        checked <- verifyBackup temporary
                        case checked of
                            Left e -> pure (Left e)
                            Right _ -> do
                                renameDirectory temporary final
                                pure
                                    ( Right
                                        BackupReport {
                                            backupPath = final
                                            , backupObjects = Map.size (catalogObjects catalog)
                                            , backupTxCount = catalogTxCount catalog
                                            , backupOriginalsLeft = length (Evidence.findAllEvidence (bookEvidence (storedState stored)))
                                            }
                                    )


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
        Right (_, catalog, _) -> do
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


{- | バックアップを空の（またはない）フォルダ @dir@ に復元し、すべてを読み込んで検証する（9.14.2）。
既存の帳簿・ファイルを上書きしない。復元した帳簿は、この端末として登録し直すまで同期に参加しない。
-}
restoreBook :: KeyStore -> FilePath -> FilePath -> UUID -> IO (Either BackupError Restored)
restoreBook keys backup dir peer = guardedIO $ runExceptT do
    existed <- liftIO (doesDirectoryExist dir)
    occupied <- liftIO if existed then not . null <$> listDirectory dir else doesFileExist dir
    -- 既存の帳簿・ファイルを上書きしない（NFR-BKP-005）
    when occupied (throwError (TargetExists dir))
    withStaging temporary \disown -> do
        _ <- ExceptT (verifyBackup backup)
        liftIO (copyTree backup temporary)
        (objects, catalogBody, catalog, sealed) <- verifyCopy
        holds <- holdsKeys (catalogRepository catalog)
        -- 鍵の有無で変わるのは、中身の検証と結果だけ。確定は共通
        restored <-
            if holds
                then RestoredVerified <$> verifyWithKeys catalogBody catalog sealed
                -- 参加する前の新しい端末：中身は参加のときに受け取った鍵で確かめる
                else pure (RestoredAwaitingKeys dir objects)
        liftIO (commit existed disown)
        pure restored
    where
        temporary = dropTrailingPathSeparator dir <> ".restoring"
        notABackup = NotABackup backup . detailReason

        -- 照合の後に差し替えられないよう、複製したものをもう一度照合してから目録を読む
        verifyCopy :: ExceptT BackupError IO (Int, Value, Catalog, BS.ByteString)
        verifyCopy = do
            objects <- ExceptT (verifyBackup temporary)
            raw <- liftIO (readStrict (backupManifestFile temporary))
            (catalogBody, catalog, sealed) <- liftEither (first notABackup (parseBackup raw))
            pure (objects, catalogBody, catalog, sealed)

        -- この端末が帳簿の最初の版のデータ鍵を持つか（構成員なら必ず持つ）。資格情報ストアが使えなければ断る
        holdsKeys :: BookId -> ExceptT BackupError IO Bool
        holdsKeys (Id repository) = do
            held <- liftIO (readKey keys repository peer (DataKey 1))
            case held of
                Left _ -> throwError (BackupFailed KeyStoreUnavailableReason)
                Right key -> pure (isJust key)

        -- 帳簿をすべて読み込んで検証し、暗号化した要約（末端と件数）を目録と照合する
        verifyWithKeys :: Value -> Catalog -> BS.ByteString -> ExceptT BackupError IO RestoreReport
        verifyWithKeys catalogBody catalog sealed = do
            stored <- withExceptT RestoredUnreadable (ExceptT (loadBook keys temporary peer))
            summary <- liftIO (decodeObject keys peer (catalogRepository catalog) Nothing sealed)
            (tips, count) <- liftEither (first notABackup (summary >>= validateSummary catalogBody))
            let
                txCount = Map.size (storedTxs stored)
            pure
                RestoreReport {
                    restoredPath = dir
                    , restoredTxCount = txCount
                    , restoredMatches = tipsOf stored == tips && txCount == count
                    , restoredReport = storedReport stored
                    }

        {- 確定：目録を外し、空の（またはない）復元先を作業用のフォルダで置き換える（9.14.2）。
        保全するのは利用者のデータとバックアップで、空の復元先フォルダそのものの属性ではない。
        * 復元先は空であることを確かめてある。その後に中身が置かれていれば removeDirectory が失敗し、中身には触れない。
        * 名前の変更に失敗したら、取り除いた復元先を空のフォルダとして作り直す（できる限り。元の権限・所有者・
          ACL は戻らず、作り直せないこともある）。作業用のフォルダは withStaging が片付ける。
        * mask_ は非同期例外を止めるだけで、ファイル操作の原子性は保証しない。取り除きと名前の変更の間で
          プロセスが止まる（強制終了・電源断）と、復元先がなく、照合済みの複製が作業用のフォルダに残る。
          次の復元はそのフォルダを消さずに 'TargetExists' で知らせる。バックアップは読むだけなので、
          作業用のフォルダを確かめて取り除けば、復元をやり直せる。
        -}
        commit :: Bool -> IO () -> IO ()
        commit existed disown = do
            removeFile (backupManifestFile temporary)
            mask_ do
                when existed (removeDirectory dir)
                -- 置き換えに失敗したら、取り除いた空の復元先を戻す（作業用のフォルダは withStaging が片付ける）
                renameDirectory temporary dir
                    `onException` when existed (void (try @IOException (createDirectory dir)))
                disown

        -- 帳簿の識別・正本・目録だけを複製する（それ以外のファイルは持ち込まない）
        copyTree from to = do
            copyFile (identityFile from) (identityFile to)
            copyFile (backupManifestFile from) (backupManifestFile to)
            files <- filesBelow (storeDir from)
            for_ files \f -> do
                let
                    target = to </> makeRelative from f
                createDirectoryIfMissing True (takeDirectory target)
                copyFile f target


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
copyBook :: FilePath -> FilePath -> BookId -> StoredBook -> IO Catalog
copyBook book target repository stored = do
    createDirectoryIfMissing True target
    copyFile (identityFile book) (identityFile target)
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
            catalogRepository = repository
            , -- ばらのファイルは一覧の先頭にあり、同じ ID の Pack の中のものより優先する
              catalogObjects =
                Map.fromListWith (\_ first' -> first') [(o, measured bytes) | (o, bytes) <- concat copiedObjects]
            , catalogManifests = Map.fromList copiedManifests
            , catalogRecovery = recovery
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
            copyFile from to
        measured bytes = (sha256 bytes, BS.length bytes)


tipsOf :: StoredBook -> Map (Id 'KTx) TxDigest
tipsOf stored =
    Map.fromList
        [ (t, stxDigest s)
        | Just lineage <- [storedLineage stored]
        , t <- toList (lineageTips lineage)
        , Just s <- [Map.lookup t (storedTxs stored)]
        ]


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
filesBelow dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then pure []
        else do
            entries <- map (dir </>) <$> listDirectory dir
            links <- filterM isLink entries
            let
                plain = filter (`notElem` links) entries
            files <- filterM doesFileExist plain
            dirs <- filterM doesDirectoryExist plain
            ((links <> files) <>) . concat <$> traverse filesBelow dirs


isLink :: FilePath -> IO Bool
isLink path = either (const False) id <$> try @IOException (pathIsSymbolicLink path)


encodeCatalog :: UUID -> UTCTime -> Catalog -> Value
encodeCatalog peer now c =
    object $
        [ "format" .= backupFormat
        , "repository" .= toStored (catalogRepository c)
        , "createdAt" .= toStored now
        , "createdBy" .= toStored peer
        , "objects" .= [entry ["id" .= toStored o] h | (o, h) <- Map.toAscList (catalogObjects c)]
        , "manifests" .= [entry ["peer" .= toStored p] h | (p, h) <- Map.toAscList (catalogManifests c)]
        , "originals" .= ([] :: [Value])
        ]
            <> ["recovery" .= entry [] recovery | Just recovery <- [catalogRecovery c]]
    where
        entry key (hash, size) = object (key <> ["hash" .= toStored hash, "size" .= size])


decodeCatalog :: Value -> Aeson.Parser Catalog
decodeCatalog = Aeson.withObject "backup-manifest" \o -> do
    version "バックアップの形式" backupFormat =<< o .: "format"
    Catalog
        <$> field o "repository"
        <*> (Map.fromList <$> (o .: "objects" >>= traverse (entry "id")))
        <*> (Map.fromList <$> (o .: "manifests" >>= traverse (entry "peer")))
        <*> (o .:? "recovery" >>= traverse (Aeson.withObject "recovery" payload))
        <*> pure Map.empty
        <*> pure 0
    where
        field o k = o .: k >>= either fail pure . parseStored
        payload o = (,) <$> field o "hash" <*> o .: "size"
        entry key = Aeson.withObject "entry" \o -> (,) <$> field o key <*> payload o


parseBackup :: BS.ByteString -> Either String (Value, Catalog, BS.ByteString)
parseBackup raw = Aeson.eitherDecodeStrict raw >>= Aeson.parseEither decodeBackup


decodeBackup :: Value -> Aeson.Parser (Value, Catalog, BS.ByteString)
decodeBackup = Aeson.withObject "backup" \o -> do
    body <- o .: "catalog"
    sealed <- o .: "sealed" >>= either fail pure . convertFromBase Base16 . TE.encodeUtf8
    catalog <- decodeCatalog body
    pure (body, catalog, sealed)


catalogHash :: Value -> ObjectHash
catalogHash = sha256 . LBS.toStrict . canonicalJson


encodeSummary :: UUID -> Value -> Catalog -> Value
encodeSummary peer catalog c =
    object
        [ "peer" .= peer
        , "epoch" .= (1 :: Int)
        , "catalogHash" .= toStored (catalogHash catalog)
        , "tips"
            .= [object ["tx" .= toStored t, "digest" .= toStored d] | (t, d) <- Map.toAscList (catalogTips c)]
        , "txCount" .= catalogTxCount c
        ]


validateSummary :: Value -> (Text, Value) -> Either String (Map (Id 'KTx) TxDigest, Int)
validateSummary catalog (kind, summary) = do
    unless (kind == "BackupSummary") (Left "バックアップの暗号化区画が不正")
    Aeson.parseEither
        ( Aeson.withObject "summary" \o -> do
            digest <- field o "catalogHash"
            unless (digest == catalogHash catalog) (fail "バックアップ目録の署名が一致しません")
            tips <-
                o .: "tips" >>= traverse (Aeson.withObject "tip" \v -> (,) <$> field v "tx" <*> field v "digest")
            count <- o .: "txCount"
            pure (Map.fromList tips, count)
        )
        summary
    where
        field o k = o .: k >>= either fail pure . parseStored


guardedIO :: IO (Either BackupError a) -> IO (Either BackupError a)
guardedIO action = either (Left . BackupFailed . detailReason . show) id <$> try @IOException action
