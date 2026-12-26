-- | 暗号文の長さから中身を読み取りにくくする詰め物（設計書 2.1）。
module Eyrie.Format.Padding
    ( paddedLength
    , pad
    , unpad
    )
where

import Control.Monad (guard)
import Data.Bits (complement, countLeadingZeros, finiteBitSize, shiftL, (.&.))
import Data.ByteString (ByteString)

import Data.ByteString qualified as BS


-- | Padmé で丸めた長さ。整数だけで計算する。長さを表す数の、下の方の桁を零にする。
paddedLength :: Int -> Int
paddedLength size
    | size < 2 = size
    | otherwise = (size + low) .&. complement low
    where
        exponentOf n = finiteBitSize n - 1 - countLeadingZeros n
        magnitude = exponentOf size
        low = (1 `shiftL` (magnitude - exponentOf magnitude - 1)) - 1


pad :: ByteString -> ByteString
pad content = content <> BS.cons 0x80 (BS.replicate (paddedLength marked - marked) 0)
    where
        marked = BS.length content + 1


unpad :: ByteString -> Maybe ByteString
unpad padded = do
    let
        marked = BS.dropWhileEnd (== 0) padded
    (content, mark) <- BS.unsnoc marked
    guard (mark == 0x80 && paddedLength (BS.length marked) == BS.length padded)
    pure content
