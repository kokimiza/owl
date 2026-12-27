-- | Ed25519 の署名（'Steady'）。
module Steady.Ed25519
    ( SecretKey
    , PublicKey
    , Signature
    , secretKey
    , publicKey
    , signature
    , generateSecretKey
    , toPublic
    , sign
    , verify
    )
where

import Control.Exception (evaluate)
import Crypto.Error (CryptoFailable (..))
import Crypto.PubKey.Ed25519 (PublicKey, SecretKey, Signature)
import Data.ByteArray (ByteArrayAccess)

import Crypto.PubKey.Ed25519 qualified as Ed

import Steady (exclusively)


secretKey :: ByteArrayAccess bytes => bytes -> CryptoFailable SecretKey
secretKey = checked Ed.secretKey


publicKey :: ByteArrayAccess bytes => bytes -> CryptoFailable PublicKey
publicKey = checked Ed.publicKey


signature :: ByteArrayAccess bytes => bytes -> CryptoFailable Signature
signature = checked Ed.signature


checked :: (bytes -> CryptoFailable a) -> bytes -> CryptoFailable a
checked make bytes =
    bytes `seq` exclusively case make bytes of
        CryptoPassed value -> value `seq` CryptoPassed value
        CryptoFailed e -> CryptoFailed e


generateSecretKey :: IO SecretKey
generateSecretKey = Ed.generateSecretKey >>= evaluate


toPublic :: SecretKey -> PublicKey
toPublic secret = secret `seq` exclusively (Ed.toPublic secret)


sign :: ByteArrayAccess message => SecretKey -> PublicKey -> message -> Signature
sign secret public message = secret `seq` public `seq` message `seq` exclusively (Ed.sign secret public message)


verify :: ByteArrayAccess message => PublicKey -> message -> Signature -> Bool
verify public message signed = public `seq` message `seq` signed `seq` exclusively (Ed.verify public message signed)
