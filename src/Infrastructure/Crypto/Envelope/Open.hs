-- | 封筒の復号と署名の検証（設計書 9.2.2）。
module Infrastructure.Crypto.Envelope.Open
    ( Contents (..)
    , OpenedObject (..)
    , openObject
    , openInspected
    , bodyBytesOf
    , authenticateObject
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value, (.:))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Bifunctor (first)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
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

import Infrastructure.Crypto (open, verifyBody)
import Infrastructure.Crypto.Envelope.Header
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..), describeFailure)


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
