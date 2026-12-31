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
* 原本（証憑）は含めない。保存先（Storage Provider）に置くものなので、どの保存先に何件あるかを示して、別に保全してもらう。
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

import Data.Aeson (object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeFileName, (</>))

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Steady.Utf8 qualified as Utf8

import Domain.Book (bookMembership)
import Domain.Membership (currentMember, memberSigningKey, membershipEpoch)
import Domain.Shared.Id (Id (..))
import Infrastructure.Backup.Catalog
import Infrastructure.Backup.File
import Infrastructure.Backup.Restore
import Infrastructure.Backup.Verify
import Infrastructure.Codec (canonicalJson)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeySlot (SigningKey), KeyStore, readKey)
import Infrastructure.IdGen (newIdSupply)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Membership (signingEpoch)
import Infrastructure.OpenBook.Session.Lineage (recordFolder, verifiedLineageIn)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout
    ( StoreReason (..)
    , renameDirectoryDurably
    , syncTree
    , withLock
    )
import Infrastructure.Store.Object (sealVerified)
import Infrastructure.Store.Tx (StoredBook (..), withConsistentBook)
import Query.OriginalPlacesView (OriginalPlacesView, originalPlaces)


data BackupReport = BackupReport {
    backupPath :: FilePath
    , backupObjects :: Int
    , backupTxCount :: Int
    , backupOriginals :: OriginalPlacesView
    -- ^ 含めなかった原本と、その保存先。別に保全する（NFR-BKP-002）
    }
    deriving stock (Eq, Show)


{- | @dest@ の下に @<帳簿のフォルダ名>-<日時>.owlbak@ を作る。帳簿をすべて検証してから、一時フォルダに書き、
目録を照合し、すべてのファイルとフォルダをディスクへ同期してから名前を変える。
-}
backupBook
    :: KeyStore -> FilePath -> UUID -> FilePath -> UTCTime -> IO (Either BackupError BackupReport)
backupBook keys book peer dest now = guardedIO do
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
            recorded <- doesDirectoryExist (recordFolder book)
            if recorded
                then lineageBackup temporary final
                else storedBackup temporary final
    where
        storedBackup temporary final = do
            -- 検証した読込と、その様子の時点のファイルの複製を一組にする（複製の間に正本が書かれたら複製し直す）
            copiedBook <-
                withConsistentBook keys book peer \stored -> case storedBookId stored of
                    Nothing -> pure Nothing
                    Just repository -> Just . (repository,stored,) <$> copyBook book temporary repository now stored
            case copiedBook of
                Left e -> pure (Left (BackupStore e))
                Right Nothing -> pure (Left (NotABook book))
                Right (Just (repository, stored, catalog)) -> do
                    objectId <- ($ 0) <$> newIdSupply
                    epoch <- signingEpoch keys book peer repository (bookMembership (storedState stored))
                    let
                        publicCatalog = encodeCatalog peer catalog
                        signedSummary = encodeSummary peer epoch publicCatalog catalog
                    sealed <-
                        -- この端末が読み戻せない要約を書くと、復元するときまで気付けない
                        sealVerified keys peer objectId repository "BackupSummary" (plainBody signedSummary)
                            >>= either fail pure
                    BS.writeFile
                        (backupManifestFile temporary)
                        ( LBS.toStrict
                            ( canonicalJson
                                ( object
                                    [ "catalog" .= publicCatalog
                                    , "sealed" .= Utf8.decodeUtf8 (convertToBase Base16 (LBS.toStrict sealed))
                                    ]
                                )
                            )
                        )
                    checked <- verifyBackup temporary
                    case checked of
                        Left e -> pure (Left e)
                        Right _ -> do
                            syncTree temporary
                            renameDirectoryDurably temporary final
                            pure
                                ( Right
                                    BackupReport {
                                        backupPath = final
                                        , backupObjects = Map.size (catalogObjects catalog)
                                        , backupTxCount = catalogTxCount catalog
                                        , backupOriginals = originalPlaces (storedState stored)
                                        }
                                )

        {- 記録のある帳簿：ロックの下で記録を開いて読み、@record/@ を複製し、読み直して
        末端と件数が同じことを確かめる。要約にはこの端末の署名の鍵で署名する。
        -}
        lineageBackup temporary final = do
            locked <- withLock book peer do
                opened <- verifiedLineageIn keys peer book
                case opened of
                    Left e -> pure (Right (Left (BackupStore e)))
                    Right Nothing -> pure (Right (Left (NotABook book)))
                    Right (Just (_, chronicle, _))
                        | Nothing <- currentMember (Id peer) (bookMembership (chronicled chronicle)) ->
                            pure (Right (Left BackupAwaitingRegistration))
                        | otherwise -> do
                            identity <- loadIdentity book
                            case identity of
                                Right (Just repository@(Id repositoryId)) -> do
                                    catalog <-
                                        copyRecordBook
                                            book
                                            temporary
                                            repository
                                            now
                                            (tipsOfChronicle chronicle)
                                            (length (transcript chronicle))
                                    again <- verifiedLineageIn keys peer book
                                    case again of
                                        Right (Just (_, reread, _))
                                            | tipsOfChronicle reread == catalogTips catalog
                                            , length (transcript reread) == catalogTxCount catalog ->
                                                Right <$> finishLineage temporary final repositoryId chronicle catalog
                                        _ -> pure (Right (Left (BackupFailed ChangedWhileReading)))
                                _ -> pure (Right (Left (NotABook book)))
            pure (either (Left . BackupStore) id locked)

        finishLineage temporary final repositoryId chronicle catalog = do
            held <- readKey keys repositoryId peer SigningKey
            case held of
                Left _ -> pure (Left (BackupFailed KeyStoreUnavailableReason))
                Right Nothing -> pure (Left (BackupFailed KeyNotRegistered))
                Right (Just secret) -> do
                    let
                        publicCatalog = encodeCatalog peer catalog
                        epoch = membershipEpoch (bookMembership (chronicled chronicle))
                        summary = encodeSummary peer epoch publicCatalog catalog
                    case signSummary (BA.convert secret) summary of
                        Just signature
                            | Just signer <- currentMember (Id peer) (bookMembership (chronicled chronicle))
                            , summarySignedBy (memberSigningKey signer) summary signature -> do
                                BS.writeFile
                                    (backupManifestFile temporary)
                                    ( LBS.toStrict
                                        ( canonicalJson
                                            ( object
                                                [ "catalog" .= publicCatalog
                                                , "summary" .= summary
                                                , "signature"
                                                    .= Utf8.decodeUtf8 (convertToBase Base16 signature)
                                                ]
                                            )
                                        )
                                    )
                                checked <- verifyBackup temporary
                                case checked of
                                    Left e -> pure (Left e)
                                    Right _ -> do
                                        syncTree temporary
                                        renameDirectoryDurably temporary final
                                        pure
                                            ( Right
                                                BackupReport {
                                                    backupPath = final
                                                    , backupObjects = Map.size (catalogFiles catalog)
                                                    , backupTxCount = catalogTxCount catalog
                                                    , backupOriginals = originalPlaces (chronicled chronicle)
                                                    }
                                            )
                        _ -> pure (Left (BackupFailed InvalidKeyMaterial))
