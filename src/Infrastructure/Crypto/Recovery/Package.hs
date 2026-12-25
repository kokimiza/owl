-- | 復旧パッケージの封緘と開封（設計書 9.8.5）。
module Infrastructure.Crypto.Recovery.Package
    ( checked
    , Package (..)
    , sealPackage
    , openPackage
    )
where

import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.UUID.Types (UUID)
import Data.Word (Word32)

import Crypto.PubKey.Ed25519 qualified as Ed
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto
import Infrastructure.Crypto.Recovery.Code


checked :: CryptoFailable a -> Either String a
checked (CryptoPassed a) = Right a
checked (CryptoFailed _) = Left "鍵の形式が不正"


-- | 復旧パッケージの中身：作成した端末、Organization Root 鍵、その端末の署名公開鍵、版ごとの DEK/EEK。
data Package = Package UUID ScrubbedBytes ScrubbedBytes [(ScrubbedBytes, ScrubbedBytes)]


-- | 復旧パッケージの形式。
sealPackage
    :: UUID
    -> UUID
    -> Ed.SecretKey
    -> ScrubbedBytes
    -> ScrubbedBytes
    -> [(ScrubbedBytes, ScrubbedBytes)]
    -> IO (Either String ByteString)
sealPackage repo peer signer code root versions = do
    salt <- getRandomBytes 16
    let
        header = "OWLRPK2" <> uuid repo <> uuid peer <> salt
        public = Ed.toPublic signer
        count = fromIntegral (length versions) :: Word32
        bundle =
            mconcat
                ( [ BA.convert
                        ( BS.pack
                            [ fromIntegral (count `div` 16777216)
                            , fromIntegral (count `div` 65536)
                            , fromIntegral (count `div` 256)
                            , fromIntegral count
                            ]
                        )
                  , root
                  , BA.convert public
                  ]
                    <> concatMap (\(dek, eek) -> [dek, eek]) versions
                )
                :: ScrubbedBytes
        signed = bundle <> BA.convert (Ed.sign signer public bundle)
    case deriveRecoveryKey code salt of
        Left e -> pure (Left e)
        Right recovery ->
            fmap (\(nonce, ciphertext) -> header <> nonce <> ciphertext) <$> sealBytes recovery header signed


openPackage :: UUID -> ScrubbedBytes -> ByteString -> Either String Package
openPackage repo code package = do
    let
        (header, payload) = BS.splitAt 55 package
        (nonce, ciphertext) = BS.splitAt 24 payload
        magic = BS.take 7 header
    unless'
        ( BS.length header == 55
            && BS.take 16 (BS.drop 7 header) == uuid repo
            && magic == "OWLRPK2"
        )
        "復旧パッケージの形式または帳簿が違う"
    oldPeer <-
        maybe
            (Left "復旧元の端末 ID が不正")
            Right
            (UUID.fromByteString (LBS.fromStrict (BS.take 16 (BS.drop 23 header))))
    recovery <- deriveRecoveryKey code (BS.drop 39 header)
    plain <- openBytes recovery nonce header ciphertext :: Either String ScrubbedBytes
    let
        (bundle, signature) = BA.splitAt (BA.length plain - 64) plain
        at n = BA.take 32 (BA.drop n bundle)
    (root, publicBytes, versions) <- do
        let
            countBytes = BA.convert (BA.take 4 bundle) :: ByteString
            count =
                foldl' (\n b -> n * 256 + fromIntegral b) 0 (BS.unpack countBytes) :: Int
        unless' (count >= 1 && count <= 10000 && BA.length bundle == 68 + 64 * count) "復旧パッケージの形式が違う"
        pure
            ( at 4
            , at 36
            , [(at (68 + 64 * i), at (100 + 64 * i)) | i <- [0 .. count - 1]]
            )
    trusted <- checked (Ed.publicKey publicBytes)
    proof <- checked (Ed.signature signature)
    unless' (Ed.verify trusted bundle proof) "復旧パッケージの署名が不正"
    pure (Package oldPeer root publicBytes versions)
    where
        unless' True _ = Right ()
        unless' False e = Left e
