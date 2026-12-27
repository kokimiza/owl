-- | 巻き戻しの検出の目印（設計書 9.4.3）。
module Infrastructure.Store.Manifest.Checkpoint
    ( hashOf
    , Checkpoint (..)
    , checkpointOf
    , loadCheckpoint
    , saveCheckpoint
    , encodeCheckpoint
    , decodeCheckpoint
    , RollbackSign (..)
    , rollbackSign
    )
where

import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Either (isRight)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe)
import Data.UUID.Types (UUID)
import Data.Word (Word64)

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Domain.Book (BookId)
import Domain.Shared.Digest (ManifestHash, digestHex, parseSha256, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson)
import Infrastructure.Crypto.KeyStore (KeyStore, readCheckpoint, writeCheckpoint)
import Infrastructure.Store.Manifest.Codec


hashOf :: BookId -> Manifest -> ManifestHash
hashOf book = sha256 . LBS.toStrict . canonicalJson . encodeManifest book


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
        <$> maybe (Left "控えのハッシュが不正") Right (parseSha256 (Utf8.decodeUtf8 (convertToBase Base16 hash)))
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
