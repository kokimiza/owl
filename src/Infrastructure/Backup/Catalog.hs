{-# LANGUAGE MultiWayIf #-}

-- | バックアップの目録と、その符号化（9.12）。
module Infrastructure.Backup.Catalog
    ( BackupError (..)
    , BackupDamage (..)
    , backupFormat
    , backupManifestFile
    , Catalog (..)
    , tipsOf
    , encodeCatalog
    , decodeCatalog
    , parseBackup
    , decodeBackup
    , catalogHash
    , encodeSummary
    , validateSummary
    )
where

import Control.Monad (unless)
import Data.Aeson (Value, object, (.:), (.:?), (.=))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import System.FilePath ((</>))

import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE

import Domain.Book (BookId, lineageTips)
import Domain.Shared.Digest (ObjectHash, TxDigest, sha256)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored, version)
import Infrastructure.Store.Layout (StoreError, StoreReason (..))
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..))


data BackupError
    = -- | 帳簿を読めない（第 7 章の検証に通らない）。先に @owl check@ で直す
      BackupStore StoreError
    | -- | 帳簿のフォルダでない（@owl.toml@ がない）
      NotABook FilePath
    | -- | 書き先が既にある（既存のバックアップ・帳簿を上書きしない。NFR-BKP-005）
      TargetExists FilePath
    | -- | バックアップの目録を読めない
      NotABackup FilePath StoreReason
    | -- | バックアップの中身が目録と合わない
      BackupDamaged [BackupDamage]
    | -- | 復元した帳簿が検証に通らない
      RestoredUnreadable StoreError
    | -- | 復元した帳簿が、バックアップした時点の帳簿と違う（復元した Tx の数・バックアップした時の Tx の数）
      RestoredDiffers Int Int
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


backupFormat :: Int
backupFormat = 2


backupManifestFile :: FilePath -> FilePath
backupManifestFile dir = dir </> "backup-manifest.json"


-- | 目録。
data Catalog = Catalog {
    catalogRepository :: BookId
    , catalogCreatedAt :: UTCTime
    , catalogObjects :: Map UUID (ObjectHash, Int)
    , catalogManifests :: Map UUID (ObjectHash, Int)
    , catalogRecovery :: Maybe (ObjectHash, Int)
    , catalogTips :: Map (Id 'KTx) TxDigest
    , catalogTxCount :: Int
    }
    deriving stock Eq


tipsOf :: StoredBook -> Map (Id 'KTx) TxDigest
tipsOf stored =
    Map.fromList
        [ (t, stxDigest s)
        | Just lineage <- [storedLineage stored]
        , t <- toList (lineageTips lineage)
        , Just s <- [Map.lookup t (storedTxs stored)]
        ]


encodeCatalog :: UUID -> Catalog -> Value
encodeCatalog peer c =
    object $
        [ "format" .= backupFormat
        , "repository" .= toStored (catalogRepository c)
        , "createdAt" .= toStored (catalogCreatedAt c)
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
        <*> field o "createdAt"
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


encodeSummary :: UUID -> Epoch -> Value -> Catalog -> Value
encodeSummary peer epoch catalog c =
    object
        [ "peer" .= peer
        , "epoch" .= toStored epoch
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
