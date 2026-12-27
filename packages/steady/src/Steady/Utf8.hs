{- | UTF-8 の復号（'Steady'）。

bytestring は、百万バイト以上の検査を @safe@ の C 呼び出しで行い、純粋な関数に見せている。途中で止められた検査を続きから
求めると、UTF-8 でないものを正しいと答える。text の復号はその答えを信じて、壊れた中身のまま文字列にする。
-}
module Steady.Utf8
    ( decodeUtf8
    , decodeUtf8'
    , decodeUtf8Lenient
    )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text.Encoding.Error (UnicodeException)

import Data.ByteString qualified as BS
import Data.Text.Encoding qualified as TE

import Steady (exclusively)


-- | UTF-8 と分かっているものだけに使う。違えば例外になる。
decodeUtf8 :: ByteString -> Text
decodeUtf8 = guarding TE.decodeUtf8


decodeUtf8' :: ByteString -> Either UnicodeException Text
decodeUtf8' = guarding TE.decodeUtf8'


-- | UTF-8 でないバイトを、置き換え文字にして読む。
decodeUtf8Lenient :: ByteString -> Text
decodeUtf8Lenient = guarding TE.decodeUtf8Lenient


{- | 短いものは守らない。検査が @unsafe@ の呼び出しで、途中で止まらないため。帳簿の復号は短い文字列を数多く読むので、
一つずつ占有する手間を掛けない。境は、bytestring が切り替える長さ（百万）より、十分に手前に置く。
-}
guarding :: (ByteString -> a) -> ByteString -> a
guarding decode input
    | BS.length input < 4096 = decode input
    | otherwise = exclusively (decode input)
