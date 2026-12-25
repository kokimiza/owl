-- | フレームと項目の符号化に共通の部品。
module Infrastructure.Ipc.Message.Wire
    ( protocolVersion
    , maxMessage
    , tokenLength
    , proofLimit
    , pairPayloadLimit
    , Exporter (..)
    , exporterBytes
    , narrow
    , uuidBytes
    , uuidOf
    , run
    , framed
    , frameLength
    )
where

import Control.Monad (guard)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word64)

import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.UUID.Types qualified as UUID


-- | プロトコルの版。
protocolVersion :: Word32
protocolVersion = 1


-- | メッセージの最大長（バイト）。
maxMessage :: Int
maxMessage = 16 * 1024 * 1024


-- | セッショントークンの長さ（バイト）。
tokenLength :: Int
tokenLength = 32


-- | 証明の長さの上限（バイト）。
proofLimit :: Int
proofLimit = 1024


-- | ペアリングの受け渡しの長さの上限（バイト。9.10.3）。
pairPayloadLimit :: Int
pairPayloadLimit = 256 * 1024


-- | TLS Exporter の値（32 バイト）。中身を表示しない。
newtype Exporter = Exporter ByteString
    deriving stock Eq


instance Show Exporter where
    show _ = "Exporter <redacted>"


exporterBytes :: Exporter -> ByteString
exporterBytes (Exporter b) = b


-- | 範囲に収まらない値は 'Nothing'（黙って切り詰めない）。
narrow :: forall a. (Bounded a, Integral a) => Word64 -> Maybe a
narrow v = fromIntegral v <$ guard (v <= fromIntegral (maxBound :: a))


uuidBytes :: UUID -> ByteString
uuidBytes = LBS.toStrict . UUID.toByteString


uuidOf :: ByteString -> Maybe UUID
uuidOf = UUID.fromByteString . LBS.fromStrict


run :: Builder -> ByteString
run = LBS.toStrict . B.toLazyByteString


-- | 長さ（4 バイト、ビッグエンディアン）を前置する。最大長を超えれば 'Nothing'。
framed :: ByteString -> Maybe ByteString
framed body
    | BS.length body > maxMessage = Nothing
    | otherwise = Just (run (B.word32BE (fromIntegral (BS.length body)) <> B.byteString body))


-- | 前置された長さを読む。最大長を超えれば 'Nothing'。
frameLength :: ByteString -> Maybe Int
frameLength header = case BS.unpack header of
    [a, b, c, d] ->
        let
            n = foldl' (\acc x -> acc `shiftL` 8 .|. fromIntegral x) 0 [a, b, c, d] :: Word64
        in
            fromIntegral n <$ guard (n <= fromIntegral maxMessage)
    _ -> Nothing
