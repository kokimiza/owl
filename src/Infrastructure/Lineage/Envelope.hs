{- | 記録の鍵の封筒（packages/eyrie/docs/design/11-owl-interplay.md 11.1）。

一つの鍵を、一人の受取人の公開鍵で包み、記録の付帯物として置く。同期とバックアップで、記録と一緒に運ばれる。

包んだ者の署名は付けない。鍵の名前は中身から決まるので、違う鍵を、その名前の鍵として受け取らせることはできない。誰に渡したと
認めるかは、記録の中の受け渡しの操作だけが決める。
-}
module Infrastructure.Lineage.Envelope
    ( Addressed (..)
    , addressed
    , wrapped
    , unwrapped
    , pieces
    , recordEnvelope
    , envelopePayload
    )
where

import Control.Monad (guard)
import Crypto.Error (maybeCryptoError)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Eyrie

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Steady.X25519 qualified as X25519

import Infrastructure.Crypto (WrappedKey (..), unwrapFrom, wrapFor)


-- | どの鍵を、どの公開鍵の持ち主に渡すか。封をしていないので、誰でも読める。
data Addressed = Addressed {
    keyInside :: KeyName
    , recipient :: ByteString
    -- ^ X25519 の公開鍵
    }
    deriving stock (Eq, Ord, Show)


envelopeKind :: Text
envelopeKind = "owl/record-key/1"


addressed :: Attachment -> Maybe Addressed
addressed one = do
    guard (kind one == envelopeKind)
    [name, to, _, _, _] <- pieces [16, 32, 32, 24, 48] (payload one)
    (`Addressed` to) <$> keyName name


wrapped :: RecordName -> Addressed -> ScrubbedBytes -> IO (Maybe Attachment)
wrapped record to raw = case maybeCryptoError (X25519.publicKey (recipient to)) of
    Nothing -> pure Nothing
    Just public -> either (const Nothing) (Just . sealed) <$> wrapFor public (purposeOf record to) raw
    where
        sealed (WrappedKey ephemeral nonce ciphertext) =
            Attachment
                envelopeKind
                (keyNameBytes (keyInside to) <> recipient to <> BA.convert ephemeral <> nonce <> ciphertext)


-- | 自分あての封筒を開ける。名前と中身の合わない鍵は、受け取らない。
unwrapped :: RecordName -> X25519.SecretKey -> Attachment -> Maybe (KeyName, ScrubbedBytes)
unwrapped record private one = do
    to <- addressed one
    guard (recipient to == BA.convert (X25519.toPublic private))
    [_, _, ephemeral, nonce, ciphertext] <- pieces [16, 32, 32, 24, 48] (payload one)
    public <- maybeCryptoError (X25519.publicKey ephemeral)
    raw <-
        either
            (const Nothing)
            Just
            (unwrapFrom private (purposeOf record to) (WrappedKey public nonce ciphertext))
    held <- recordKey raw
    guard (nameOfKey record held == Just (keyInside to))
    pure (keyInside to, raw)


purposeOf :: RecordName -> Addressed -> ByteString
purposeOf record to =
    BS.concat ["owl/record-key/1", recordNameBytes record, keyNameBytes (keyInside to), recipient to]


-- | 決まった長さに、余りなく切り分ける。
pieces :: [Int] -> ByteString -> Maybe [ByteString]
pieces lengths bytes
    | BS.length bytes == sum lengths = Just (snd (foldr cut (bytes, []) lengths))
    | otherwise = Nothing
    where
        cut size (rest, taken) =
            let
                (before, piece) = BS.splitAt (BS.length rest - size) rest
            in
                (before, piece : taken)


-- | 付帯物として置く前の封筒。参加の応答で渡すときも、同じ形にする。
recordEnvelope :: ByteString -> Attachment
recordEnvelope = Attachment envelopeKind


envelopePayload :: Attachment -> ByteString
envelopePayload = payload
