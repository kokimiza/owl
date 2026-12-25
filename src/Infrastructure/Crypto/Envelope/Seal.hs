-- | 封筒の作成と、値の差し替え（設計書 9.2.2・9.15.3）。
module Infrastructure.Crypto.Envelope.Seal
    ( encryptObject
    , replaceValues
    )
where

import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.RFC8785 (encodeCanonical)
import Data.Bifunctor (first)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.UUID.Types (UUID)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.Aeson qualified as A
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE

import Infrastructure.Crypto (open, seal, signBody)
import Infrastructure.Crypto.Envelope.Header
import Infrastructure.Crypto.ObjectFailure (ObjectFailure (..), describeFailure)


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
