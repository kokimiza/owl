-- | 封筒の見出しと、開く前に確かめられる部分（設計書 9.2.2）。
module Infrastructure.Crypto.Envelope.Header
    ( Header (..)
    , magic
    , headerBytes
    , inspectHeader
    , Inspected (..)
    , inspectedHeader
    , inspectEnvelope
    , parsed
    , unsignedSignature
    , nilUuid
    , signer
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.:), (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Data.Aeson qualified as A
import Data.Aeson.Types qualified as A
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..), describeFailure)


data Header = Header {objectId :: UUID, repository :: UUID, keyVersion :: Word32}
    deriving stock (Eq, Show)


magic :: ByteString
magic = "OWLOBJ\n"


headerBytes :: Header -> ByteString
headerBytes h =
    LBS.toStrict
        ( encodeCanonical
            ( object
                [ "format" .= (2 :: Int)
                , "repository" .= repository h
                , "objectId" .= objectId h
                , "keyRef" .= object ["kind" .= ("DEK" :: Text), "version" .= keyVersion h]
                , "aead" .= ("xchacha20poly1305/1" :: Text)
                ]
            )
        )


inspectHeader :: ByteString -> Either String (Header, ByteString)
inspectHeader input =
    first
        describeFailure
        ((\(Inspected header _ payload) -> (header, payload)) <$> inspectEnvelope input)


-- | 解析した Envelope：見出し、その正規形のバイト列（AAD に使う）、残り（nonce と暗号文）。
data Inspected = Inspected Header ByteString ByteString


inspectedHeader :: Inspected -> Header
inspectedHeader (Inspected header _ _) = header


-- | Envelope の見出しを一度だけ解析する。復号（'openInspected'）は同じ値を使い、見出しを解析し直さない。
inspectEnvelope :: ByteString -> Either ObjectFailure Inspected
inspectEnvelope input = do
    rest <- maybe (Left (BrokenObject "Envelope の magic が不正")) Right (BS.stripPrefix magic input)
    let
        (raw, payload) = BS.break (== 10) rest
    when (BS.length raw > 1024 || BS.null payload) (Left (BrokenObject "Envelope の見出しが不正"))
    value <- first BrokenObject (A.eitherDecodeStrict raw)
    -- 形式と暗号方式を先に見る。知らない形式なら、残りの欄を読めなくても壊れたとはみなさない
    (format, aead) <-
        parsed (A.withObject "Envelope" \o -> (,) <$> o .: "format" <*> o .: "aead") value
    unless
        (format == (2 :: Int) && aead == ("xchacha20poly1305/1" :: Text))
        (Left (NewerObject "未対応の Envelope または暗号方式"))
    (kind, version, identifier, repo) <-
        parsed
            ( A.withObject "Envelope" \o -> do
                (kind, version) <-
                    o .: "keyRef" >>= A.withObject "keyRef" \k -> (,) <$> k .: "kind" <*> k .: "version"
                (kind,version,,) <$> o .: "objectId" <*> o .: "repository"
            )
            value
    unless (kind == ("DEK" :: Text)) (Left (NewerObject "未知の鍵の種類"))
    when (version == 0) (Left (BrokenObject "鍵の版が不正"))
    let
        header = Header identifier repo version
    unless (headerBytes header == raw) (Left (NotCanonical "非正規の Envelope"))
    pure (Inspected header raw (BS.drop 1 payload))


-- | 欄を読む。読めなければ壊れたオブジェクト。
parsed :: (Value -> A.Parser a) -> Value -> Either ObjectFailure a
parsed parser = first BrokenObject . A.parseEither parser


-- | 署名を持たないオブジェクトの署名の欄。これ以外の形は拒否する。
unsignedSignature :: Value
unsignedSignature = object ["alg" .= ("none" :: Text), "peer" .= nilUuid]


nilUuid :: UUID
nilUuid = UUID.nil


signer :: Value -> Either String (UUID, Word32)
signer =
    A.parseEither
        ( A.withObject "signed body" \o -> do
            peer <- o .: "peer"
            epoch <- o .: "epoch"
            when (epoch == 0) (fail "Epoch が不正")
            pure (peer, epoch)
        )
