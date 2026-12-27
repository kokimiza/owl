-- | HKDF-SHA256（'Steady'）。
module Steady.HKDF (derive) where

import Crypto.Hash (SHA256)
import Data.ByteArray (ByteArray, ByteArrayAccess)
import Data.ByteString (ByteString)

import Crypto.KDF.HKDF qualified as HKDF

import Steady (exclusively)


-- | salt・鍵の材料・用途（info）・長さから鍵を導く（extract と expand を続けて行う）。
derive
    :: (ByteArray out, ByteArrayAccess material) => ByteString -> material -> ByteString -> Int -> out
derive salt material info size =
    salt
        `seq` material
        `seq` info
        `seq` exclusively (HKDF.expand (HKDF.extract salt material :: HKDF.PRK SHA256) info size)
