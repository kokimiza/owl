-- | 署名付きオブジェクトの Envelope（9.2.2）。署名者の信頼鍵は呼び出し側から受け取る。
module Infrastructure.Crypto.Envelope
    ( Header (..)
    , encryptObject
    , replaceValues
    , Contents (..)
    , OpenedObject (..)
    , Inspected
    , inspectedHeader
    , inspectEnvelope
    , openObject
    , openInspected
    , authenticateObject
    , inspectHeader
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.:), (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Bifunctor (first)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as A
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto (open, seal, signBody, verifyBody)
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


{- | 署名者の欄が nil の body（統合 Tx、9.3.3）は署名せず、署名の欄を 'unsignedSignature' の一つの形に固定する
（同じ body に署名の欄だけが違う変種を作れないようにする）。
-}
encryptObject
    :: Header
    -> ScrubbedBytes
    -> Ed.SecretKey
    -> Text
    -> Value
    -> Maybe Value
    -- ^ 署名の外に置く値（@values@、9.15.3）
    -> IO (Either String ByteString)
encryptObject h dek secret kind body values = case signed of
    Left e -> pure (Left e)
    Right bytes -> do
        let
            aad = magic <> headerBytes h <> "\n"
        fmap (\(nonce, ciphertext) -> aad <> nonce <> ciphertext) <$> seal dek aad bytes
    where
        signed = do
            when (keyVersion h == 0) (Left "鍵の版が不正")
            (peer, epoch) <- signer body
            when (peer == nilUuid && isJust values) (Left "署名のないオブジェクトに値がある")
            signature <-
                if peer == nilUuid
                    then Right unsignedSignature
                    else do
                        sig <- signBody secret kind body
                        pure
                            ( object
                                [ "alg" .= ("ed25519/1" :: Text)
                                , "peer" .= peer
                                , "epoch" .= epoch
                                , "value" .= TE.decodeUtf8 (convertToBase Base16 sig)
                                ]
                            )
            pure
                ( LBS.toStrict
                    ( encodeCanonical
                        ( object
                            (["kind" .= kind, "body" .= body, "signature" .= signature] <> ["values" .= v | Just v <- [values]])
                        )
                    )
                )


{- | 署名の外に置いた値（@values@）だけを置き換えて、同じ見出し・同じ鍵で封をし直す（値の抹消、9.15.3）。
body と署名は元のまま。値のないオブジェクトは拒否する。
-}
replaceValues
    :: UUID -> ScrubbedBytes -> (Value -> Value) -> ByteString -> IO (Either String ByteString)
replaceValues repo dek change input = case rewritten of
    Left e -> pure (Left e)
    Right (aad, plain) -> fmap (\(nonce, ciphertext) -> aad <> nonce <> ciphertext) <$> seal dek aad plain
    where
        rewritten = do
            Inspected h raw payload <- first describeFailure (inspectEnvelope input)
            unless (repository h == repo) (Left (describeFailure ForeignObject))
            let
                aad = magic <> raw <> "\n"
                (nonce, sealed) = BS.splitAt 24 payload
            plain <- open dek nonce aad sealed >>= A.eitherDecodeStrict
            case KeyMap.lookup "values" plain of
                Nothing -> Left "値のないオブジェクト"
                Just values ->
                    Right
                        (aad, LBS.toStrict (encodeCanonical (A.Object (KeyMap.insert "values" (change values) plain))))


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


{- | 復号した内容：種類・body と、body の正規形のバイト列（平文から切り出したもの。'TxDigest' などはこれから計算し、
body を符号化し直さない）、署名の外に置いた値（@values@。body のハッシュとの照合は呼び出し側が行う）。
-}
data Contents = Contents {
    contentsKind :: Text
    , contentsBody :: Value
    , contentsBodyBytes :: ByteString
    , contentsValues :: Maybe Value
    }


-- | 復号したオブジェクト。署名者の欄で、署名付きか署名なし（統合 Tx、9.3.3）かが決まる。
data OpenedObject
    = {- | 署名者・Epoch、内容（署名と平文の正規形は未検証）、信頼鍵で署名と正規形を検証する手続き。
      未検証の内容を使ってよいのは、同じバイト列をこの端末が以前に検証したと分かっているときだけ（状態キャッシュ、9.13.1）。
      -}
      SignedObject UUID Word32 Contents (Ed.PublicKey -> Either ObjectFailure Contents)
    | -- | 署名者の欄が nil（署名の欄は 'unsignedSignature' の形に限る）。内容の正しさは呼び出し側が親から計算し直して確かめる
      UnsignedObject Contents


{- | オブジェクトを一度だけ復号・解析し、署名者の欄で署名付きか署名なしかを分ける。
署名なしは署名者の欄が nil のときだけ許す。DEK の認証付き暗号が、組織の鍵を持つ者だけが作れたことを保証する。
-}
openObject :: UUID -> Maybe UUID -> ScrubbedBytes -> ByteString -> Either ObjectFailure OpenedObject
openObject repo expected dek input = inspectEnvelope input >>= openInspected repo expected dek


-- | 解析済みの Envelope を復号する（'openObject'）。見出しの正規形は 'inspectEnvelope' が確かめたものを AAD に使う。
openInspected
    :: UUID -> Maybe UUID -> ScrubbedBytes -> Inspected -> Either ObjectFailure OpenedObject
openInspected repo expected dek (Inspected h raw payload) = do
    unless (repo == repository h && all (== objectId h) expected) (Left ForeignObject)
    let
        (nonce, sealed) = BS.splitAt 24 payload
    bytes <- first NotDecryptable (open dek nonce (magic <> raw <> "\n") sealed)
    value <- first BrokenObject (A.eitherDecodeStrict bytes)
    (kind, body, signature, values) <-
        parsed
            ( A.withObject "signed object" \o -> do
                -- 欄は三つと、署名の外に置く値だけ。余分な欄は body のバイト列（'bodyBytesOf'）に紛れて TxDigest を変えうる
                let
                    values = KeyMap.lookup "values" o
                unless (KeyMap.size o == 3 + length values) (fail "署名データの欄が余分")
                (,,,values) <$> o .: "kind" <*> o .: "body" <*> o .: "signature"
            )
            value
    (peer, epoch) <- first BrokenObject (signer body)
    when (peer == nilUuid && isJust values) (Left wrongSigner)
    contents <- (\b -> Contents kind body b values) <$> bodyBytesOf bytes kind signature values
    let
        canonical = unless (LBS.toStrict (encodeCanonical value) == bytes) (Left (NotCanonical "非正規の署名データ"))
    if peer == nilUuid
        then do
            unless (signature == unsignedSignature) (Left wrongSigner)
            canonical
            pure (UnsignedObject contents)
        else do
            (alg, sigPeer, sigEpoch, encoded) <-
                first SignatureRejected $
                    A.parseEither
                        ( A.withObject "signature" \o -> do
                            -- 署名の欄は署名の対象の外にある。余分な欄を許すと、同じ署名のまま違うオブジェクトを作れる
                            unless (KeyMap.size o == 4) (fail "署名の欄が余分")
                            (,,,) <$> o .: "alg" <*> o .: "peer" <*> o .: "epoch" <*> o .: "value"
                        )
                        signature
            unless (alg == ("ed25519/1" :: Text) && sigPeer == peer && sigEpoch == epoch) (Left wrongSigner)
            sig <- first SignatureRejected (convertFromBase Base16 (TE.encodeUtf8 encoded))
            pure $ SignedObject peer epoch contents \public -> do
                first SignatureRejected (verifyBody public kind body sig)
                canonical
                pure contents
    where
        wrongSigner = SignatureRejected "署名者または署名方式が不正"


{- | 正規形の平文 @{"body":B,"kind":K,"signature":S}@（値があれば続けて @"values":V@）から B のバイト列を切り出す（RFC 8785 は欄の名前の順に並べ、
入れ子の値もそれぞれ正規形なので、B は body の正規形そのもの）。形が合わなければ正規形でない。
-}
bodyBytesOf :: ByteString -> Text -> Value -> Maybe Value -> Either ObjectFailure ByteString
bodyBytesOf plain kind signature values = maybe (Left (NotCanonical "非正規の署名データ")) Right do
    rest <- BS.stripPrefix "{\"body\":" plain
    BS.stripSuffix suffix rest
    where
        suffix =
            LBS.toStrict
                ( ",\"kind\":"
                    <> encodeCanonical (A.String kind)
                    <> ",\"signature\":"
                    <> encodeCanonical signature
                    <> foldMap (\v -> ",\"values\":" <> encodeCanonical v) values
                    <> "}"
                )


-- | 署名付きのオブジェクトだけを開く。
authenticateObject
    :: UUID
    -> Maybe UUID
    -> ScrubbedBytes
    -> ByteString
    -> Either String (UUID, Word32, Ed.PublicKey -> Either String (Text, Value))
authenticateObject repo expected dek input =
    first describeFailure (openObject repo expected dek input) >>= \case
        SignedObject peer epoch _ verify ->
            Right (peer, epoch, fmap (\c -> (contentsKind c, contentsBody c)) . first describeFailure . verify)
        UnsignedObject _ -> Left "署名者または署名方式が不正"
