{-# LANGUAGE CPP #-}

-- | HTTP の要求と応答の表現と接続（https の接続先はまだ扱えないので断る）。
module Infrastructure.Storage.S3.Http
    ( maxResponseBytes
    , renderHttpRequest
    , parseHttpResponse
    , decodeChunked
    , httpTransport
    )
where

import Data.ByteString (ByteString)
import Data.Char (isDigit)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8


#if !defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket, try)
import Data.Maybe (fromMaybe)
import Network.Socket
    ( AddrInfo (..)
    , SocketType (..)
    , close
    , connect
    , defaultHints
    , getAddrInfo
    , socket
    )
import Network.Socket.ByteString (recv, sendAll)
#endif

import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.S3.Config
import Infrastructure.Storage.S3.Signature


-- HTTP 輸送 --------------------------------------------------------------------

-- | 応答本文の上限。原本は全体をメモリに読む既存の形に合わせる。
maxResponseBytes :: Int
maxResponseBytes = 512 * 1024 * 1024


renderHttpRequest :: S3Request -> ByteString
renderHttpRequest request =
    TE.encodeUtf8
        ( T.intercalate
            "\r\n"
            ( [ requestMethod request <> " " <> requestTarget request <> " HTTP/1.1"
              ]
                <> [name <> ": " <> value | (name, value) <- requestHeaders request]
                <> [ "content-length: " <> T.show (BS.length (requestBody request))
                   , "connection: close"
                   , ""
                   , ""
                   ]
            )
        )
        <> requestBody request


-- | HTTP 応答を読む。長さが合わない・大きすぎる応答は拒否する。
parseHttpResponse :: ByteString -> Either StorageError S3Response
parseHttpResponse bytes = do
    (head', body) <- case BS.breakSubstring "\r\n\r\n" bytes of
        (h, rest)
            | BS.null rest -> Left ProviderFailure
            | otherwise -> Right (h, BS.drop 4 rest)
    lines' <- case BC.lines head' of
        [] -> Left ProviderFailure
        ls -> Right (map (BC.dropWhileEnd (== '\r')) ls)
    status <- case lines' of
        first : _
            | ["HTTP/1.1", code, _] <- take 3 (BC.words first)
            , Just (n, rest) <- BC.readInt code
            , BS.null rest ->
                Right n
            | ["HTTP/1.0", code, _] <- take 3 (BC.words first)
            , Just (n, rest) <- BC.readInt code
            , BS.null rest ->
                Right n
        _ -> Left ProviderFailure
    headers <- traverse headerLine (drop 1 lines')
    content <- case lookup "transfer-encoding" headers of
        Just encoding
            | "chunked" `T.isInfixOf` T.toLower encoding -> decodeChunked body
        _ -> case lookup "content-length" headers of
            Just lengthText
                | Just (n, rest) <- BC.readInt (TE.encodeUtf8 lengthText)
                , BS.null rest
                , n >= 0
                , n <= maxResponseBytes
                , BS.length body >= n ->
                    Right (BS.take n body)
            Just _ -> Left ProviderFailure
            Nothing
                | BS.length body <= maxResponseBytes -> Right body
                | otherwise -> Left ProviderFailure
    pure (S3Response status headers content)
    where
        headerLine line = case BC.break (== ':') line of
            (name, rest)
                | not (BS.null name)
                , Just (':', value) <- BC.uncons rest ->
                    Right
                        ( T.toLower (Utf8.decodeUtf8Lenient (BC.strip name))
                        , Utf8.decodeUtf8Lenient (BC.strip value)
                        )
            _ -> Left ProviderFailure


decodeChunked :: ByteString -> Either StorageError ByteString
decodeChunked = go []
    where
        go chunks rest = case BC.breakSubstring "\r\n" rest of
            (sizeLine, after)
                | BS.null after -> Left ProviderFailure
                | otherwise -> do
                    size <- readHex (BC.takeWhile (/= ';') sizeLine)
                    let
                        body = BS.drop 2 after
                    if size == 0
                        then Right (BS.concat (reverse chunks))
                        else
                            if BS.length body < size + 2
                                || BS.take 2 (BS.drop size body) /= "\r\n"
                                || sum (map BS.length chunks) + size > maxResponseBytes
                                then Left ProviderFailure
                                else go (BS.take size body : chunks) (BS.drop (size + 2) body)
        readHex text
            | BS.null text = Left ProviderFailure
            | otherwise =
                BC.foldl'
                    ( \acc c -> do
                        value <- acc
                        digit <- hexDigit c
                        let
                            next = value * 16 + digit
                        if next > maxResponseBytes then Left ProviderFailure else Right next
                    )
                    (Right 0)
                    text
        hexDigit c
            | isDigit c = Right (fromEnum c - fromEnum '0')
            | c >= 'a' && c <= 'f' = Right (fromEnum c - fromEnum 'a' + 10)
            | c >= 'A' && c <= 'F' = Right (fromEnum c - fromEnum 'A' + 10)
            | otherwise = Left ProviderFailure


{- | HTTP の輸送。https は未対応として拒否する（平文へ落とさない）。
Windows では @network@ を使わないため未対応とする。
-}
httpTransport :: S3Config -> IO (Either StorageError S3Transport)
#if defined(mingw32_HOST_OS)
httpTransport _config = pure (Left EndpointUnsupported)
#else
httpTransport config
    | s3Scheme config /= "http" = pure (Left EndpointUnsupported)
    | otherwise = pure (Right (S3Transport (sendHttp config)))


sendHttp :: S3Config -> S3Request -> IO (Either StorageError S3Response)
sendHttp config request = do
    resolved <-
        try @IOException
            ( getAddrInfo
                (Just defaultHints {addrSocketType = Stream})
                (Just (T.unpack (s3Host config)))
                (Just (show (fromMaybe 80 (s3Port config))))
            )
    case resolved of
        Left _ -> pure (Left ProviderUnreachable)
        Right [] -> pure (Left ProviderUnreachable)
        Right (address : _) -> do
            outcome <-
                try @IOException $
                    bracket (socket (addrFamily address) Stream (addrProtocol address)) close \sock -> do
                        connect sock (addrAddress address)
                        sendAll sock (renderHttpRequest request)
                        readAll sock []
            pure case outcome of
                Left _ -> Left ProviderUnreachable
                Right bytes -> parseHttpResponse bytes
    where
        readAll sock chunks = do
            chunk <- recv sock 65536
            if BS.null chunk
                then pure (BS.concat (reverse chunks))
                else
                    if sum (map BS.length chunks) + BS.length chunk > maxResponseBytes + 65536
                        then pure (BS.concat (reverse (chunk : chunks)))
                        else readAll sock (chunk : chunks)
#endif
