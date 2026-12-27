-- | Argon2（'Steady'）。
module Steady.Argon2 (Options (..), Variant (..), Version (..), hash) where

import Crypto.Error (CryptoFailable (..))
import Crypto.KDF.Argon2 (Options (..), Variant (..), Version (..))
import Data.ByteArray (ByteArray, ByteArrayAccess)
import Data.ByteString (ByteString)

import Crypto.KDF.Argon2 qualified as Argon2

import Steady (exclusively)


hash
    :: (ByteArray out, ByteArrayAccess password)
    => Options -> password -> ByteString -> Int -> CryptoFailable out
hash options password salt size =
    password `seq` salt `seq` exclusively case Argon2.hash options password salt size of
        CryptoPassed out -> out `seq` CryptoPassed out
        CryptoFailed e -> CryptoFailed e
