-- | ハッシュ（'Steady'）。
module Steady.Hash
    ( HashAlgorithm
    , SHA256 (..)
    , Digest
    , hashWith
    , hashParts
    )
where

import Crypto.Hash (Digest, HashAlgorithm, SHA256 (..))
import Data.ByteArray (ByteArrayAccess)
import Data.ByteString (ByteString)

import Crypto.Hash qualified as Hash

import Steady (exclusively)


hashWith
    :: (ByteArrayAccess input, HashAlgorithm algorithm) => algorithm -> input -> Digest algorithm
hashWith algorithm input = input `seq` exclusively (Hash.hashWith algorithm input)


-- | つないだものと同じハッシュを、つながずに求める。
hashParts :: HashAlgorithm algorithm => algorithm -> [ByteString] -> Digest algorithm
hashParts algorithm parts =
    foldr seq () parts `seq`
        exclusively (Hash.hashFinalize (Hash.hashUpdates (Hash.hashInitWith algorithm) parts))
