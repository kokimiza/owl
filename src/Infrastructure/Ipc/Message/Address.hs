-- | 通信の相手のアドレスの表記。
module Infrastructure.Ipc.Message.Address
    ( Address (..)
    , mkAddress
    , unspecifiedFor
    , anyIpv4
    , parseAddress
    , ipv6Groups
    , renderAddress
    , longestZeroRun
    )
where

import Control.Monad (guard)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.Text (Text)
import Data.Word (Word16, Word8)
import Numeric (showHex)

import Data.ByteString qualified as BS
import Data.Text qualified as T


-- | アドレス（IPv4 は 4 バイト、IPv6 は 16 バイト）。
data Address = Address {
    addressIp :: ByteString
    , addressPort :: Word16
    }
    deriving stock (Eq, Show)


mkAddress :: ByteString -> Word16 -> Maybe Address
mkAddress ip port
    | BS.length ip `elem` [4, 16] = Just (Address ip port)
    | otherwise = Nothing


{- | @address@ と同じ種類（IPv4・IPv6）の任意のアドレスと空きポート（9.10.1）。
接続するだけの端末は、相手と同じ種類のソケットで待ち受けないと相手へ送れない（IPv6 だけの LAN など）。
-}
unspecifiedFor :: Address -> Address
unspecifiedFor address = Address (BS.replicate (BS.length (addressIp address)) 0) 0


-- | IPv4 の任意のアドレスと空きポート（@0.0.0.0:0@）。
anyIpv4 :: Address
anyIpv4 = Address (BS.replicate 4 0) 0


{- | @a.b.c.d:port@（IPv4）または @[…]:port@（IPv6）を読む。
IPv6 の埋め込みの IPv4・ゾーン（@%eth0@）は読まない（IPC のアドレスにゾーンの欄がない）。
-}
parseAddress :: Text -> Maybe Address
parseAddress t = case T.stripPrefix "[" t of
    Just rest -> do
        let
            (inner, after) = T.breakOn "]:" rest
        port <- T.stripPrefix "]:" after >>= decimal 65535
        groups <- ipv6Groups inner
        mkAddress (BS.pack (concatMap octetsOf groups)) (fromIntegral port)
    Nothing -> case T.splitOn ":" t of
        [host, port] -> do
            octets <- traverse (decimal 255) (T.splitOn "." host)
            guard (length octets == 4)
            p <- decimal 65535 port
            mkAddress (BS.pack (map fromIntegral octets)) (fromIntegral p)
        _ -> Nothing
    where
        -- 先頭の 0 を許さない（同じ値に二つの書き方を許さない）
        decimal :: Int -> Text -> Maybe Int
        decimal limit d = do
            guard (not (T.null d) && T.length d <= 5 && T.all isDigit d)
            guard (d == "0" || T.take 1 d /= "0")
            let
                n = T.foldl' (\acc c -> acc * 10 + fromEnum c - fromEnum '0') 0 d
            n <$ guard (n <= limit)
        octetsOf :: Word16 -> [Word8]
        octetsOf g = [fromIntegral (g `shiftR` 8), fromIntegral g]


-- | 8 つの 16 ビットの組。@::@ は一度だけ、1 つ以上の 0 の組を表す。
ipv6Groups :: Text -> Maybe [Word16]
ipv6Groups text = case T.splitOn "::" text of
    [whole] -> do
        groups <- side whole
        groups <$ guard (length groups == 8)
    [left, right] -> do
        ls <- side left
        rs <- side right
        let
            zeros = 8 - length ls - length rs
        guard (zeros >= 1)
        pure (ls <> replicate zeros 0 <> rs)
    _ -> Nothing
    where
        side part
            | T.null part = Just []
            | otherwise = traverse hex16 (T.splitOn ":" part)
        hex16 g = do
            guard (T.length g >= 1 && T.length g <= 4 && T.all isHexDigit g)
            pure (T.foldl' (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 g)


-- | 表示用。IPv6 は @[…]:port@ で、最も長い 0 の連なり（2 組以上、同じ長さなら最初）を @::@ にする（RFC 5952）。
renderAddress :: Address -> Text
renderAddress (Address ip port)
    | BS.length ip == 4 = T.intercalate "." (map (T.show) (BS.unpack ip)) <> suffix
    | otherwise = "[" <> compressed (groupsOf (BS.unpack ip)) <> "]" <> suffix
    where
        suffix = ":" <> T.show port
        groupsOf (hi : lo : rest) = (fromIntegral hi `shiftL` 8 .|. fromIntegral lo :: Word16) : groupsOf rest
        groupsOf _ = []
        hex g = T.pack (showHex g "")
        joined = T.intercalate ":" . map hex
        compressed groups = case longestZeroRun groups of
            Just (start, len) -> joined (take start groups) <> "::" <> joined (drop (start + len) groups)
            Nothing -> joined groups


-- | 2 組以上の 0 の連なりのうち最も長いもの（同じ長さなら最初）の位置と長さ。
longestZeroRun :: [Word16] -> Maybe (Int, Int)
longestZeroRun groups = foldl' longer Nothing runs
    where
        runs =
            [ (i, length (takeWhile (== 0) (drop i groups)))
            | (i, g, previous) <- zip3 [0 ..] groups (1 : groups)
            , g == 0
            , previous /= 0
            ]
        longer best candidate@(_, len)
            | len < 2 = best
            | otherwise = case best of
                Just (_, bestLen) | bestLen >= len -> best
                _ -> Just candidate
