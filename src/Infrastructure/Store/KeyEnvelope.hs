{- | 包装された鍵の配布の記録（設計書 9.8.3）。

DEK で暗号化せず、包装した端末の署名を付けて Canonical Store のオブジェクトとして置く
（受け取る端末はまだ DEK を持っていない）。秘密鍵そのものは含まない。
-}
module Infrastructure.Store.KeyEnvelope
    ( KeyEnvelope (..)
    , envelopeBody
    , encodeKeyEnvelope
    , decodeKeyEnvelope
    )
where

import Control.Monad (unless)
import Crypto.Error (CryptoFailable (..))
import Data.Aeson (Key, Value (..), object, (.:), (.=))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as BA
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8
import Steady.X25519 qualified as X25519

import Domain.Membership (OrganizationId, PeerId)
import Domain.Shared.Epoch (Epoch)
import Infrastructure.Codec (Stored (..), exactRecord, parseStored)
import Infrastructure.Crypto (KeyPurpose (..), WrappedKey (..))


{- | 包装された鍵の配布（9.8.3）。DEK で暗号化せず、包装した端末の署名を付ける
（受け取る端末はまだ DEK を持っていない）。秘密鍵そのものは含まない。
-}
data KeyEnvelope = KeyEnvelope {
    envelopeRepository :: UUID
    , envelopeOrganization :: OrganizationId
    , envelopeRecipient :: PeerId
    , envelopePurpose :: KeyPurpose
    , envelopeVersion :: Word32
    , envelopeWrapper :: PeerId
    , envelopeEpoch :: Epoch
    , envelopeWrapped :: WrappedKey
    , envelopeSignature :: ByteString
    }
    deriving stock Eq


envelopeBody :: KeyEnvelope -> Value
envelopeBody e =
    object
        [ "format" .= (1 :: Int)
        , "kind" .= ("KeyEnvelope" :: Text)
        , "repository" .= toStored (envelopeRepository e)
        , "organization" .= toStored (envelopeOrganization e)
        , "recipient" .= toStored (envelopeRecipient e)
        , "purpose" .= purposeLabel (envelopePurpose e)
        , "version" .= envelopeVersion e
        , "wrapper" .= toStored (envelopeWrapper e)
        , "epoch" .= toStored (envelopeEpoch e)
        , "ephemeral" .= hex (ephemeralBytes (envelopeWrapped e))
        , "nonce" .= hex (nonceOf (envelopeWrapped e))
        , "ciphertext" .= hex (ciphertextOf (envelopeWrapped e))
        ]
    where
        hex :: ByteString -> Text
        hex = Utf8.decodeUtf8 . convertToBase Base16
        purposeLabel = \case DEK -> "DEK" :: Text; EEK -> "EEK"
        ephemeralBytes (WrappedKey public _ _) = BA.convert public
        nonceOf (WrappedKey _ nonce _) = nonce
        ciphertextOf (WrappedKey _ _ ciphertext) = ciphertext


encodeKeyEnvelope :: KeyEnvelope -> Value
encodeKeyEnvelope e = case envelopeBody e of
    Object fields ->
        Object
            ( KeyMap.insert
                "signature"
                (String (Utf8.decodeUtf8 (convertToBase Base16 (envelopeSignature e))))
                fields
            )
    other -> other


-- | 包装した鍵のオブジェクトの欄（9.8.3）。署名は 'envelopeBody' から作り直した値で確かめるので、知らない欄は許さない。
keyEnvelopeFields :: [Key]
keyEnvelopeFields =
    [ "format"
    , "kind"
    , "repository"
    , "organization"
    , "recipient"
    , "purpose"
    , "version"
    , "wrapper"
    , "epoch"
    , "ephemeral"
    , "nonce"
    , "ciphertext"
    , "signature"
    ]


decodeKeyEnvelope :: Value -> Either String KeyEnvelope
decodeKeyEnvelope = Aeson.parseEither $ exactRecord "KeyEnvelope" keyEnvelopeFields \o -> do
    format <- o .: "format"
    unless (format == (1 :: Int)) (fail "KeyEnvelope の形式が不正")
    kind <- o .: "kind"
    unless (kind == ("KeyEnvelope" :: Text)) (fail "KeyEnvelope でない")
    purposeText <- o .: "purpose"
    purpose <- case purposeText :: Text of
        "DEK" -> pure DEK
        "EEK" -> pure EEK
        _ -> fail "鍵の用途が不正"
    ephemeral <- unhex =<< o .: "ephemeral"
    public <- case X25519.publicKey ephemeral of
        CryptoPassed p -> pure p
        CryptoFailed _ -> fail "一時公開鍵が不正"
    KeyEnvelope
        <$> field o "repository"
        <*> field o "organization"
        <*> field o "recipient"
        <*> pure purpose
        <*> o .: "version"
        <*> field o "wrapper"
        <*> field o "epoch"
        <*> (WrappedKey public <$> (unhex =<< o .: "nonce") <*> (unhex =<< o .: "ciphertext"))
        <*> (unhex =<< o .: "signature")
    where
        field o k = o .: k >>= either fail pure . parseStored
        unhex :: Text -> Aeson.Parser ByteString
        unhex t = either fail pure (convertFromBase Base16 (TE.encodeUtf8 t))


instance Show KeyEnvelope where
    show e =
        "KeyEnvelope {recipient = "
            <> show (envelopeRecipient e)
            <> ", purpose = "
            <> show (envelopePurpose e)
            <> ", version = "
            <> show (envelopeVersion e)
            <> ", wrapper = "
            <> show (envelopeWrapper e)
            <> "}"
