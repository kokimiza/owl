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

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.Functor ((<&>))
import Data.Map.Strict (Map)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Crypto.Hash qualified as Hash
import Data.ByteArray qualified as BA
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book (BookId)
import Domain.Shared.Digest (ManifestHash)
import Infrastructure.Codec.Redactable (plainBody)
import Infrastructure.Crypto.KeyStore (KeyStore)
import Infrastructure.Store.Identity (loadIdentity)
import Infrastructure.Store.Layout
    ( StoreError (..)
    , manifestsDir
    , readStrict
    , unreadableObject
    , writeDurably
    )
import Infrastructure.Store.Manifest.Checkpoint
import Infrastructure.Store.Manifest.Codec
import Infrastructure.Store.Manifest.Seen
import Infrastructure.Store.Object (decodeObject, sealVerified)


manifestPath :: FilePath -> UUID -> FilePath
manifestPath root peer = manifestsDir root </> (UUID.toString peer <> ".owl")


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
