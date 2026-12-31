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
    , signSummary
    , summarySignedBy
    , summaryPeer
    , tipsOfChronicle
    , decodeSignedSummary
    )
where

import Control.Monad (unless)
import Crypto.Error (CryptoFailable (..))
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
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Ed25519 qualified as Ed

import Domain.Book (BookId, lineageTips)
import Domain.Membership (MemberSigningKey, memberSigningKeyBytes)
import Domain.Shared.Digest (ObjectHash, TxDigest, sha256)
import Domain.Shared.Epoch (Epoch)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (Stored (..), canonicalJson, parseStored)
import Infrastructure.Lineage.Application (txOf)
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Store.Layout (StoreError, StoreReason (..))
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..))


data BackupError
    = -- | 帳簿を読めない（第 7 章の検証に通らない）。先に @owl check@ で直す
      BackupStore StoreError
    | BackupAwaitingRegistration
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


-- | 今書く形式。記録のファイルの一覧を持つ。2 は古い保存のオブジェクトの一覧で、読むだけ残す。
backupFormat :: Int
backupFormat = 3


backupManifestFile :: FilePath -> FilePath
backupManifestFile dir = dir </> "backup-manifest.json"


-- | 目録。
data Catalog = Catalog {
    catalogFormat :: Int
    , catalogRepository :: BookId
    , catalogCreatedAt :: UTCTime
    , catalogObjects :: Map UUID (ObjectHash, Int)
    , catalogManifests :: Map UUID (ObjectHash, Int)
    , catalogRecovery :: Maybe (ObjectHash, Int)
    , catalogFiles :: Map FilePath (ObjectHash, Int)
    -- ^ 記録のファイル（帳簿のフォルダからの相対パス）。形式 3 で使う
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
        [ "format" .= catalogFormat c
        , "repository" .= toStored (catalogRepository c)
        , "createdAt" .= toStored (catalogCreatedAt c)
        , "createdBy" .= toStored peer
        , "originals" .= ([] :: [Value])
        ]
            <> if catalogFormat c >= 3
                then
                    [ "files"
                        .= [ entry ["path" .= T.pack path] measured
                           | (path, measured) <- Map.toAscList (catalogFiles c)
                           ]
                    ]
                else
                    [ "objects" .= [entry ["id" .= toStored o] h | (o, h) <- Map.toAscList (catalogObjects c)]
                    , "manifests" .= [entry ["peer" .= toStored p] h | (p, h) <- Map.toAscList (catalogManifests c)]
                    ]
                        <> ["recovery" .= entry [] recovery | Just recovery <- [catalogRecovery c]]
    where
        entry key (hash, size) = object (key <> ["hash" .= toStored hash, "size" .= size])


decodeCatalog :: Value -> Aeson.Parser Catalog
decodeCatalog = Aeson.withObject "backup-manifest" \o -> do
    format <- o .: "format"
    unless (format `elem` [2, 3]) (fail "バックアップの形式が不正")
    objects <-
        if format >= 3
            then pure Map.empty
            else Map.fromList <$> (o .: "objects" >>= traverse (entry "id"))
    manifests <-
        if format >= 3
            then pure Map.empty
            else Map.fromList <$> (o .: "manifests" >>= traverse (entry "peer"))
    recovery <-
        if format >= 3
            then pure Nothing
            else o .:? "recovery" >>= traverse (Aeson.withObject "recovery" payload)
    files <-
        if format >= 3
            then Map.fromList <$> (o .: "files" >>= traverse entryPath)
            else pure Map.empty
    Catalog format
        <$> field o "repository"
        <*> field o "createdAt"
        <*> pure objects
        <*> pure manifests
        <*> pure recovery
        <*> pure files
        <*> pure Map.empty
        <*> pure 0
    where
        field o k = o .: k >>= either fail pure . parseStored
        payload o = (,) <$> field o "hash" <*> o .: "size"
        entry key = Aeson.withObject "entry" \o -> (,) <$> field o key <*> payload o
        entryPath = Aeson.withObject "entry" \o -> (,) . T.unpack <$> o .: "path" <*> payload o


parseBackup :: BS.ByteString -> Either String (Value, Catalog, BS.ByteString)
parseBackup raw = Aeson.eitherDecodeStrict raw >>= Aeson.parseEither decodeBackup


decodeBackup :: Value -> Aeson.Parser (Value, Catalog, BS.ByteString)
decodeBackup = Aeson.withObject "backup" \o -> do
    body <- o .: "catalog"
    catalog <- decodeCatalog body
    sealed <-
        if catalogFormat catalog >= 3
            then do
                summary <- (o .: "summary" :: Aeson.Parser Value)
                signature <- (o .: "signature" :: Aeson.Parser Text)
                pure
                    ( LBS.toStrict
                        (canonicalJson (object ["summary" .= summary, "signature" .= signature]))
                    )
            else o .: "sealed" >>= either fail pure . convertFromBase Base16 . TE.encodeUtf8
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


{- | 要約への署名。作った端末の署名の鍵で、要約の正規化した JSON に署名する。
要約そのものは平文で目録に併記する。末端と件数は、記録のファイルを持つ者には数えられるものである。
-}
signSummary :: BS.ByteString -> Value -> Maybe BS.ByteString
signSummary secret summary = case Ed.secretKey secret of
    CryptoPassed key -> Just (BA.convert (Ed.sign key (Ed.toPublic key) (canonicalBytes summary)))
    CryptoFailed _ -> Nothing


-- | 要約の署名が、その公開鍵のものか。
summarySignedBy :: MemberSigningKey -> Value -> BS.ByteString -> Bool
summarySignedBy public summary signature =
    case (Ed.publicKey (memberSigningKeyBytes public), Ed.signature signature) of
        (CryptoPassed known, CryptoPassed signed) -> Ed.verify known (canonicalBytes summary) signed
        _ -> False


canonicalBytes :: Value -> BS.ByteString
canonicalBytes = LBS.toStrict . canonicalJson


-- | 要約を作った端末。
summaryPeer :: Value -> Maybe UUID
summaryPeer summary =
    either (const Nothing) Just
        . Aeson.parseEither
            (Aeson.withObject "summary" (\o -> o .: "peer" >>= either fail pure . parseStored))
        $ summary


-- | 記録から読んだ帳簿の末端。読んだ先端と、合わない系列の先端のうち、ダイジェストのあるもの。
tipsOfChronicle :: Chronicle -> Map (Id 'KTx) TxDigest
tipsOfChronicle chronicle =
    Map.fromList
        [ (t, digest)
        | t <- map txOf (Set.toList (readUpTo chronicle)) <> beyond chronicle
        , Just digest <- [Map.lookup t (txDigests chronicle)]
        ]


-- | 目録に併記した要約と、その署名（16 進）を取り出す。
decodeSignedSummary :: BS.ByteString -> Either String (Value, BS.ByteString)
decodeSignedSummary raw = do
    value <- Aeson.eitherDecodeStrict raw
    Aeson.parseEither
        ( Aeson.withObject "signed summary" \o -> do
            summary <- (o .: "summary" :: Aeson.Parser Value)
            signature <-
                (o .: "signature" :: Aeson.Parser Text)
                    >>= either fail pure . convertFromBase Base16 . TE.encodeUtf8
            pure (summary, signature)
        )
        value
