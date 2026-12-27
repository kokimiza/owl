-- | HMAC-SHA256（'Steady'）。
module Steady.HMAC (hmac, hmacParts) where

import Crypto.Hash (Digest, SHA256)
import Data.ByteArray (ByteArrayAccess)
import Data.ByteString (ByteString)

import Crypto.MAC.HMAC qualified as HMAC

import Steady (exclusively)


hmac :: ByteArrayAccess key => key -> ByteString -> Digest SHA256
hmac key message = hmacParts key [message]


-- | つないだものと同じ値を、つながずに求める。
hmacParts :: ByteArrayAccess key => key -> [ByteString] -> Digest SHA256
hmacParts key parts =
    key
        `seq` foldr seq () parts
        `seq` exclusively (HMAC.hmacGetDigest (HMAC.finalize (HMAC.updates (HMAC.initialize key) parts)))
