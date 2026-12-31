{-# LANGUAGE MultiWayIf #-}

-- | バックアップからの復元。
module Infrastructure.Backup.Restore
    ( RestoreReport (..)
    , Restored (..)
    , restoreBook
    )
where

import Control.Exception (IOException, mask_, onException, try)
import Control.Monad (unless, void, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , listDirectory
    , removeDirectory
    , removeDirectoryRecursive
    , removeFile
    )
import System.FilePath (dropTrailingPathSeparator, makeRelative, takeDirectory, (</>))

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map

import Domain.Book (bookMembership)
import Domain.Membership (findAllMembers, memberPeer, memberSigningKey)
import Domain.Shared.Id (Id (..))
import Infrastructure.Backup.Catalog
import Infrastructure.Backup.File
import Infrastructure.Backup.Verify
import Infrastructure.Crypto.KeyStore (KeySlot (DataKey, SigningKey), KeyStore, readKey)
import Infrastructure.Crypto.ObjectFailure (describeFailure)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.OpenBook.Session.Lineage (verifiedLineageIn)
import Infrastructure.Store.Identity (identityFile)
import Infrastructure.Store.Layout
    ( StoreReason (..)
    , detailReason
    , readStrict
    , renameDirectoryDurably
    , storeDir
    , syncTree
    )
import Infrastructure.Store.Layout.Failure (StoreError (..))
import Infrastructure.Store.Object (decodeObject)
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), loadBook)
import Query.OriginalPlacesView (OriginalPlacesView, originalPlaces)


data RestoreReport = RestoreReport {
    restoredPath :: FilePath
    , restoredTxCount :: Int
    , restoredBackupAt :: UTCTime
    -- ^ バックアップを作った日時
    , restoredOriginals :: OriginalPlacesView
    -- ^ バックアップに含まれない原本と、その保存先
    , restoredReport :: LoadReport
    }
    deriving stock (Eq, Show)


{- | 復元の結果。鍵を持つ端末（構成員）は中身まで検証し（バックアップした時点の帳簿と違えば確定しない）、鍵をまだ持たない新しい端末は、
目録とハッシュの照合だけで複製を置く。中身は参加のときに受け取った鍵で確かめる（9.10.3）。
-}
data Restored
    = RestoredVerified RestoreReport
    | -- | 置いた場所・照合したオブジェクトの数・目録にある作成の日時（鍵がないので、署名はまだ確かめていない）
      RestoredAwaitingKeys FilePath Int UTCTime
    deriving stock (Eq, Show)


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
        -- 旧目録が写しを含む場合も、全ファイルを照合した後、開く前に除く。
        when (catalogFormat catalog >= 3) $ liftIO do
            let
                record = temporary </> "record"
            names <- listDirectory record
            for_ (filter (`notElem` recordParts) names) \name -> do
                let
                    path = record </> name
                directory <- doesDirectoryExist path
                if directory then removeDirectoryRecursive path else removeFile path
        holds <- holdsKeys catalog
        -- 鍵の有無で変わるのは、中身の検証と結果だけ。確定は共通
        restored <-
            if holds
                then RestoredVerified <$> verifyWithKeys catalogBody catalog sealed
                -- 参加する前の新しい端末：中身は参加のときに受け取った鍵で確かめる
                else pure (RestoredAwaitingKeys dir objects (catalogCreatedAt catalog))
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
        holdsKeys :: Catalog -> ExceptT BackupError IO Bool
        holdsKeys catalog = do
            let
                Id repository = catalogRepository catalog
                slot = if catalogFormat catalog >= 3 then SigningKey else DataKey 1
            held <- liftIO (readKey keys repository peer slot)
            case held of
                Left _ -> throwError (BackupFailed KeyStoreUnavailableReason)
                Right key -> pure (isJust key)

        -- 帳簿をすべて読み込んで検証し、暗号化した要約（末端と件数）を目録と照合する
        verifyWithKeys :: Value -> Catalog -> BS.ByteString -> ExceptT BackupError IO RestoreReport
        verifyWithKeys catalogBody catalog sealed
            | catalogFormat catalog >= 3 = verifyRecord catalogBody catalog sealed
            | otherwise = do
                stored <- withExceptT RestoredUnreadable (ExceptT (loadBook keys temporary peer))
                summary <- liftIO (decodeObject keys peer (catalogRepository catalog) Nothing sealed)
                (tips, count) <-
                    liftEither (first notABackup (first describeFailure summary >>= validateSummary catalogBody))
                let
                    txCount = Map.size (storedTxs stored)
                -- 末端の TxDigest と件数が違う帳簿は、開いて使えてしまわないよう確定しない（NFR-BKP-004）
                unless (tipsOf stored == tips && txCount == count) (throwError (RestoredDiffers txCount count))
                pure
                    RestoreReport {
                        restoredPath = dir
                        , restoredTxCount = txCount
                        , restoredBackupAt = catalogCreatedAt catalog
                        , restoredOriginals = originalPlaces (storedState stored)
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
            syncTree temporary
            mask_ do
                when existed (removeDirectory dir)
                -- 置き換えに失敗したら、取り除いた空の復元先を戻す（作業用のフォルダは withStaging が片付ける）
                renameDirectoryDurably temporary dir
                    `onException` when existed (void (try @IOException (createDirectory dir)))
                disown

        -- 帳簿の識別・正本・目録だけを複製する（それ以外のファイルは持ち込まない）
        copyTree from to = do
            copyWritable (identityFile from) (identityFile to)
            copyWritable (backupManifestFile from) (backupManifestFile to)
            recorded <- doesDirectoryExist (from </> "record")
            files <- filesBelow (if recorded then from </> "record" else storeDir from)
            for_ files \f -> do
                let
                    target = to </> makeRelative from f
                createDirectoryIfMissing True (takeDirectory target)
                copyWritable f target

        -- 記録のある帳簿：記録を開いて読み、要約の署名を作った端末の公開鍵で確かめ、末端と件数を比べる
        verifyRecord :: Value -> Catalog -> BS.ByteString -> ExceptT BackupError IO RestoreReport
        verifyRecord catalogBody catalog sealed = do
            opened <- liftIO (verifiedLineageIn keys peer temporary)
            chronicle <- case opened of
                Left e -> throwError (RestoredUnreadable e)
                Right Nothing -> throwError (RestoredUnreadable (detailStore temporary))
                Right (Just (_, chronicle, _)) -> pure chronicle
            (summary, signature) <- liftEither (first notABackup (decodeSignedSummary sealed))
            creator <- maybe (throwError (notABackup "要約を作った端末が分かりません")) pure (summaryPeer summary)
            let
                signers =
                    [ memberSigningKey member
                    | member <- findAllMembers (bookMembership (chronicled chronicle))
                    , memberPeer member == Id creator
                    ]
            unless (any (\public -> summarySignedBy public summary signature) signers) $
                throwError (NotABackup backup BackupCatalogSignatureMismatch)
            (tips, count) <-
                liftEither (first notABackup (validateSummary catalogBody ("BackupSummary", summary)))
            let
                txCount = length (transcript chronicle)
            unless (tipsOfChronicle chronicle == tips && txCount == count) $
                throwError (RestoredDiffers txCount count)
            pure
                RestoreReport {
                    restoredPath = dir
                    , restoredTxCount = txCount
                    , restoredBackupAt = catalogCreatedAt catalog
                    , restoredOriginals = originalPlaces (chronicled chronicle)
                    , restoredReport =
                        LoadReport {
                            reportProblems = []
                            , reportPending = []
                            , reportUnreachable = []
                            , reportRollback = Nothing
                            , reportLeftovers = []
                            , reportSeenLost = False
                            , reportCopiesDiffer = False
                            }
                    }
            where
                detailStore path = StoreFailed (ExternalReason ("記録がありません：" <> path))
