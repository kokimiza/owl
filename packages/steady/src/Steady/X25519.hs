-- | X25519 の鍵交換（'Steady'）。
module Steady.X25519
    ( SecretKey
    , PublicKey
    , DhSecret
    , secretKey
    , publicKey
    , generateSecretKey
    , toPublic
    , dh
    )
where

import Control.Exception (evaluate)
import Crypto.Error (CryptoFailable (..))
import Crypto.PubKey.Curve25519 (DhSecret, PublicKey, SecretKey)
import Data.ByteArray (ByteArrayAccess)

import Crypto.PubKey.Curve25519 qualified as X25519

import Steady (exclusively)


secretKey :: ByteArrayAccess bytes => bytes -> CryptoFailable SecretKey
secretKey = checked X25519.secretKey


publicKey :: ByteArrayAccess bytes => bytes -> CryptoFailable PublicKey
publicKey = checked X25519.publicKey


checked :: (bytes -> CryptoFailable a) -> bytes -> CryptoFailable a
checked make bytes =
    bytes `seq` exclusively case make bytes of
        CryptoPassed value -> value `seq` CryptoPassed value
        CryptoFailed e -> CryptoFailed e


generateSecretKey :: IO SecretKey
generateSecretKey = X25519.generateSecretKey >>= evaluate


toPublic :: SecretKey -> PublicKey
toPublic secret = secret `seq` exclusively (X25519.toPublic secret)


dh :: PublicKey -> SecretKey -> DhSecret
dh public secret = public `seq` secret `seq` exclusively (X25519.dh public secret)
