-- | 長さを前に付けた並び（設計書 2.2、2.8）。
module Eyrie.Format.Bytes
    ( measured
    , takeMeasured
    , takeCount
    )
where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder


-- | 長さ（4 バイト、ビッグエンディアン）と中身。
measured :: ByteString -> Builder
measured bytes = Builder.word32BE (fromIntegral (BS.length bytes)) <> Builder.byteString bytes


-- | 先頭の 4 バイト（ビッグエンディアン）と、残り。
takeCount :: ByteString -> Maybe (Int, ByteString)
takeCount bytes = do
    let
        (size, rest) = BS.splitAt 4 bytes
    guard (BS.length size == 4)
    pure (BS.foldl' (\n w -> n * 256 + fromIntegral w) 0 size, rest)


-- | 先頭の一つと、残り。長さのとおりに中身がなければ、読まない。
takeMeasured :: ByteString -> Maybe (ByteString, ByteString)
takeMeasured bytes = do
    (expected, rest) <- takeCount bytes
    guard (BS.length rest >= expected)
    pure (BS.splitAt expected rest)
