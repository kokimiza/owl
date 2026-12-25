{-# LANGUAGE DefaultSignatures #-}

-- | 正規化した JSON（設計書 9.2.3）。
module Infrastructure.Codec.Json
    ( canonicalJson
    )
where

import Data.Aeson (Value (..))
import Data.Aeson.RFC8785 (encodeCanonical)

import Data.ByteString.Lazy qualified as LBS


-- | RFC 8785 に従った正規化 JSON（9.2.3）。
canonicalJson :: Value -> LBS.ByteString
canonicalJson = encodeCanonical
