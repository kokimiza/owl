{- | Manifest（設計書 9.4）：端末が「自分の正本はこの末端の集合である」とした目録。端末ごとに一つ、
@store/manifests/<peer-id>.owl@ に Envelope で包んで置き、書込のたびに置き換える。

* @seq@ は端末ごとに単調に増え、@previous@ は直前の Manifest の 'ManifestHash' で連鎖させる。
* @tips@ は Tx DAG の末端と 'TxDigest'。末端から親の 'TxDigest' をたどれば、すべての Tx が保護される。
* @.owl/state/manifest-seen.toml@ に、各端末について最後に受け入れた @seq@ を置き、巻き戻しを検出する（9.4.3）。
* 自端末の最後の Manifest の控え（'Checkpoint'）を OS の資格情報ストアに置き、フォルダごとの巻き戻しも検出する。

Envelope が署名と暗号化を担い、鍵の版は Envelope の見出しに記録される。@epoch@ は Manifest が表す状態の Membership Epoch
（参加の直後に、自端末の登録がまだ届いていない間は、その登録の Epoch。'Infrastructure.Membership.signingEpoch'）。
-}
module Infrastructure.Store.Manifest
    ( Manifest (..)
    , manifestFormat
    , manifestPath
    , seenFile
    , encodeManifest
    , decodeManifest
    , loadManifest
    , readManifestBytes
    , saveManifest
    , commitManifest
    , sealManifest
    , hashOf
    , loadSeen
    , decodeSeen
    , encodeSeen
    , saveSeen
    , manifestAnnouncement
    , Checkpoint (..)
    , checkpointOf
    , loadCheckpoint
    , saveCheckpoint
    , RollbackSign (..)
    , rollbackSign
    )
where

import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.Aeson (Value, object, (.:), (.=))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Either (isRight)
import Data.Functor ((<&>))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Crypto.Hash qualified as Hash
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID
import Toml qualified

import Domain.Book (BookId)
import Domain.Shared.Digest (ManifestHash, TxDigest, digestHex, parseSha256, sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec
    ( Stored (..)
    , canonicalJson
    , exactFields
    , exactRecord
    , parseStored
    , version
    )
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeyStore, readCheckpoint, writeCheckpoint)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout
    ( StoreError (..)
    , manifestsDir
    , readStrict
    , stateDir
    , unreadableObject
    , writeDurably
    )
import Infrastructure.Store.Object (decodeObject, sealVerified)


data Manifest = Manifest {
    manifestPeer :: UUID
    , manifestEpoch :: Epoch
    , manifestSeq :: Word64
    , manifestPrevious :: Maybe ManifestHash
    , manifestTips :: Map (Id 'KTx) TxDigest
    , manifestTxCount :: Int
    -- ^ 末端から到達できる Tx の数（読込時の照合に使う）
    , manifestCreatedAt :: UTCTime
    -- ^ 端末の時計による。順序の根拠にしない
    }
    deriving stock (Eq, Show)


manifestFormat :: Int
manifestFormat = 1


epochValue :: Epoch -> Integer
epochValue (Epoch n) = toInteger n


manifestPath :: FilePath -> UUID -> FilePath
manifestPath root peer = manifestsDir root </> (UUID.toString peer <> ".owl")


seenFile :: FilePath -> FilePath
seenFile root = stateDir root </> "manifest-seen.toml"


-- | 正規化する body。帳簿の ID も含める（別の帳簿の Manifest と取り違えない）。
encodeManifest :: BookId -> Manifest -> Value
encodeManifest book m =
    object
        [ "format" .= manifestFormat
        , "repository" .= toStored book
        , "peer" .= toStored (manifestPeer m)
        , "epoch" .= epochValue (manifestEpoch m)
        , "seq" .= manifestSeq m
        , "previous" .= maybe Aeson.Null toStored (manifestPrevious m)
        , "tips"
            .= [object ["tx" .= toStored t, "digest" .= toStored d] | (t, d) <- Map.toAscList (manifestTips m)]
        , "txCount" .= manifestTxCount m
        , "createdAt" .= toStored (manifestCreatedAt m)
        ]


decodeManifest :: BookId -> Value -> Either String Manifest
decodeManifest book = Aeson.parseEither $ Aeson.withObject "Manifest" \o -> do
    version "Manifest の形式" manifestFormat =<< o .: "format"
    exactFields
        "Manifest"
        ["format", "repository", "peer", "epoch", "seq", "previous", "tips", "txCount", "createdAt"]
        o
    owner <- field o "repository"
    if owner /= book
        then fail "他の帳簿の Manifest"
        else
            Manifest
                <$> field o "peer"
                <*> (o .: "epoch" >>= epochOf)
                <*> o .: "seq"
                <*> (o .: "previous" >>= \case Aeson.Null -> pure Nothing; v -> Just <$> stored v)
                <*> (Map.fromList <$> (o .: "tips" >>= traverse tipOf))
                <*> o .: "txCount"
                <*> field o "createdAt"
    where
        epochOf n
            | n >= 1 = pure (Epoch n)
            | otherwise = fail "Membership Epoch が不正"
        stored :: Stored a => Value -> Aeson.Parser a
        stored = either fail pure . parseStored
        field o k = o .: k >>= stored
        tipOf = exactRecord "tip" ["tx", "digest"] \o -> (,) <$> field o "tx" <*> field o "digest"


{- | @owner@ の最新の Manifest と、その 'ManifestHash' を、読む端末（@reader@）の鍵で読む。まだなければ 'Nothing'。
読めない・他の帳簿のもの・他の端末のものは 'Unreadable'。
-}
loadManifest
    :: KeyStore
    -> FilePath
    -> BookId
    -> UUID
    -> UUID
    -> IO (Either StoreError (Maybe (Manifest, ManifestHash)))
loadManifest keys root book reader owner = do
    exists <- doesFileExist file
    if not exists
        then pure (Right Nothing)
        else readStrict file >>= fmap (fmap Just) . readManifestBytes keys root book reader owner
    where
        file = manifestPath root owner


{- | @owner@ の Manifest のバイト列を、読む端末（@reader@）が持つ鍵で検証して読む。鍵の置き場は端末ごとなので、
他の端末の Manifest を読むときも、鍵は自端末のものを使う。読んだバイト列をそのまま判断の根拠にするときに使う。
-}
readManifestBytes
    :: KeyStore
    -> FilePath
    -> BookId
    -> UUID
    -> UUID
    -> ByteString
    -> IO (Either StoreError (Manifest, ManifestHash))
readManifestBytes keys root book reader owner bytes = do
    decoded <- decodeObject keys reader book Nothing bytes
    pure case decoded of
        Left reason -> Left (unreadableObject file reason)
        Right ("Manifest", body) -> case decodeManifest book body of
            Left reason -> Left (Unreadable file reason)
            Right m
                | manifestPeer m /= owner -> Left (Unreadable file "他の端末の Manifest")
                | otherwise -> Right (m, hashOf book m)
        Right (kind, _) -> Left (Unreadable file ("Manifest でない：" <> T.unpack kind))
    where
        file = manifestPath root owner


-- | 置き換える（一時ファイル・ディスクへの同期・名前の変更）。@objectId@ は新しい UUIDv7。
saveManifest :: KeyStore -> FilePath -> BookId -> UUID -> Manifest -> IO ManifestHash
saveManifest keys root book objectId m = do
    bytes <- sealManifest keys book objectId m >>= either fail pure
    writeDurably
        root
        True
        (manifestPath root (manifestPeer m))
        bytes
    void (saveCheckpoint keys book (manifestPeer m) (checkpointOf book m))
    pure (hashOf book m)


{- | 自端末の新しい Manifest（@sealed@ は @m@ を封じたもの）を確定する（9.5.1 の手順 5）。Manifest → 受け入れた番号の記録 →
資格情報ストアの控えの順に書く。どこで止まっても、控えと記録は書いた Manifest より新しくならないので、中断を巻き戻しと
取り違えない。書いた番号の記録のバイト列を返す。

控えを書けなくても失敗にしない。Tx と Manifest は既に確定していて、控えが古いままでも誤った警告にはならない
（次に書くまで、一つ前の控えまでの巻き戻ししか見つけられないだけ）。
-}
commitManifest
    :: KeyStore -> FilePath -> BookId -> Map UUID Word64 -> Manifest -> LBS.ByteString -> IO ByteString
commitManifest keys root book seen m sealed = do
    let
        seenBytes = encodeSeen seen
    writeDurably root True (manifestPath root (manifestPeer m)) sealed
    writeDurably root True (seenFile root) (LBS.fromStrict seenBytes)
    void (saveCheckpoint keys book (manifestPeer m) (checkpointOf book m))
    pure seenBytes


sealManifest :: KeyStore -> BookId -> UUID -> Manifest -> IO (Either String LBS.ByteString)
sealManifest keys book objectId m = sealVerified keys (manifestPeer m) objectId book "Manifest" (plainBody (encodeManifest book m))


hashOf :: BookId -> Manifest -> ManifestHash
hashOf book = sha256 . LBS.toStrict . canonicalJson . encodeManifest book


{- | 各端末について最後に受け入れた @seq@。ファイルがなければ空。あるのに読めなければ 'Nothing'
（巻き戻しを検出できないことを知らせる。正本には影響しない。9.1.2）。
-}
loadSeen :: FilePath -> IO (Maybe (Map UUID Word64))
loadSeen root = do
    exists <- doesFileExist (seenFile root)
    bytes <- try @IOException (readStrict (seenFile root))
    pure case bytes of
        _ | not exists -> Just Map.empty
        Right b -> decodeSeen b
        Left _ -> Nothing


-- | 記録のファイルの中身を読む。読めなければ 'Nothing'。
decodeSeen :: ByteString -> Maybe (Map UUID Word64)
decodeSeen bytes = case TE.decodeUtf8' bytes of
    Right t
        | Toml.Success _ table <- Toml.decode t
        , Just seen <- traverse (\(k, n) -> (,n) <$> UUID.fromText k) (Map.toList (table :: Map Text Word64)) ->
            Just (Map.fromList seen)
    _ -> Nothing


encodeSeen :: Map UUID Word64 -> ByteString
encodeSeen seen =
    TE.encodeUtf8 . T.unlines $
        "# 各端末について最後に受け入れた Manifest の番号（設計書 9.4.3）。端末ローカル。"
            : ["\"" <> UUID.toText p <> "\" = " <> T.show n | (p, n) <- Map.toAscList seen]


saveSeen :: FilePath -> Map UUID Word64 -> IO ()
saveSeen root = writeDurably root True (seenFile root) . LBS.fromStrict . encodeSeen


-- | 自端末が最後に書いた Manifest の控え：番号と 'ManifestHash'。
data Checkpoint = Checkpoint {
    checkpointSeq :: Word64
    , checkpointHash :: ManifestHash
    }
    deriving stock (Eq, Show)


checkpointOf :: BookId -> Manifest -> Checkpoint
checkpointOf book m = Checkpoint (manifestSeq m) (hashOf book m)


-- | 控えを読む。まだなければ @Right Nothing@、読めない・形が違うなら 'Left'（巻き戻しを確かめられないことを知らせる）。
loadCheckpoint :: KeyStore -> BookId -> UUID -> IO (Either String (Maybe Checkpoint))
loadCheckpoint keys (Id repository) peer =
    readCheckpoint keys repository peer <&> \case
        Left e -> Left (show e)
        Right stored -> traverse (decodeCheckpoint . BA.convert) stored


-- | 控えを置き換える。書けたら真。
saveCheckpoint :: KeyStore -> BookId -> UUID -> Checkpoint -> IO Bool
saveCheckpoint keys (Id repository) peer checkpoint = case encodeCheckpoint checkpoint of
    Left _ -> pure False
    Right bytes -> isRight <$> writeCheckpoint keys repository peer (BA.convert bytes)


-- | 番号（8 バイト、ビッグエンディアン）とハッシュ（32 バイト）。
encodeCheckpoint :: Checkpoint -> Either String ByteString
encodeCheckpoint (Checkpoint n hash) = do
    raw <- convertFromBase Base16 (TE.encodeUtf8 (digestHex hash))
    pure (LBS.toStrict (Builder.toLazyByteString (Builder.word64BE n)) <> raw)


decodeCheckpoint :: ByteString -> Either String Checkpoint
decodeCheckpoint bytes =
    Checkpoint (BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 number)
        <$> maybe (Left "控えのハッシュが不正") Right (parseSha256 (TE.decodeUtf8 (convertToBase Base16 hash)))
    where
        (number, hash) = BS.splitAt 8 bytes


-- | 自端末の Manifest が、この端末が最後に書いたものではないことを示す食い違い（9.4.3）。
data RollbackSign
    = -- | 番号が、以前に書いた・受け入れた番号より小さい（実際・以前）
      OlderThanSeen Word64 Word64
    | -- | この番号（またはその直前の番号）で書いたものと、内容が違う
      DiffersFromSeen Word64
    deriving stock (Eq, Show)


{- | 自端末の Manifest を、受け入れた番号の記録（@recorded@）と控えに照らす。

控えが一つ前の番号のものなら、控えを書く前に止まったか控えを書けなかっただけなので、@previous@ が控えのものであることを
確かめる。それより前の控えとの間は、途中の Manifest が残っていないので確かめられない（食い違いとはしない）。
Manifest がないのに控えや記録があれば、番号 0 への巻き戻しとして扱う。
-}
rollbackSign :: BookId -> Maybe Manifest -> Maybe Word64 -> Maybe Checkpoint -> Maybe RollbackSign
rollbackSign book own recorded checkpoint
    | number < newest = Just (OlderThanSeen number newest)
    | Just m <- own
    , Just c <- checkpoint
    , hashOf book m /= checkpointHash c
    , number == checkpointSeq c
        || number == checkpointSeq c + 1 && manifestPrevious m /= Just (checkpointHash c) =
        Just (DiffersFromSeen number)
    | otherwise = Nothing
    where
        number = maybe 0 manifestSeq own
        newest = max (fromMaybe 0 recorded) (maybe 0 checkpointSeq checkpoint)


{- | 他の端末に告知する帳簿の要約（9.9.1）：自端末の Manifest の @seq@ と、Manifest のファイルの SHA-256。
Manifest がまだなければ 'Nothing'。
-}
manifestAnnouncement :: KeyStore -> FilePath -> UUID -> IO (Maybe (Word64, ByteString))
manifestAnnouncement keys root peer =
    loadIdentity root >>= \case
        Right (Just book) -> do
            -- 一度だけ読み、そのバイト列から seq とハッシュの両方を取る（読み直すと、その間の追記で食い違う）
            let
                file = manifestPath root peer
            exists <- doesFileExist file
            bytes <- if exists then Just <$> readStrict file else pure Nothing
            case bytes of
                Nothing -> pure Nothing
                Just raw ->
                    readManifestBytes keys root book peer peer raw <&> \case
                        Right (m, _) -> Just (manifestSeq m, BA.convert (Hash.hashWith Hash.SHA256 raw))
                        Left _ -> Nothing
        _ -> pure Nothing
