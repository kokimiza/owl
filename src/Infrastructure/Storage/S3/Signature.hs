-- | 要求の署名（AWS Signature Version 4）。
module Infrastructure.Storage.S3.Signature
    ( S3Request (..)
    , S3Response (..)
    , S3Transport (..)
    , signRequest
    , hostHeader
    , hexDigest
    , hexBytes
    , canonicalUri
    , canonicalQuery
    , uriEncode
    )
where

import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)

import Crypto.Hash qualified as Hash
import Crypto.MAC.HMAC qualified as HMAC
import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.S3.Config


-- | 輸送へ渡す要求。見出しの名前は小文字。
data S3Request = S3Request {
    requestMethod :: Text
    , requestTarget :: Text
    -- ^ パスとクエリ（@\/bucket\/key@、@\/bucket?list-type=2&prefix=…@）
    , requestHeaders :: [(Text, Text)]
    , requestBody :: ByteString
    }
    deriving stock (Eq, Show)


data S3Response = S3Response {
    responseStatus :: Int
    , responseHeaders :: [(Text, Text)]
    , responseBody :: ByteString
    }
    deriving stock (Eq, Show)


-- | 輸送。実装が二つある（HTTP と、テストの疑似 S3）ので関数のレコードにする。
newtype S3Transport = S3Transport {
    sendRequest :: S3Request -> IO (Either StorageError S3Response)
    }


-- | SigV4 で署名する。秘密鍵そのものは見出しに入らない。
signRequest :: S3Config -> S3Credentials -> UTCTime -> S3Request -> S3Request
signRequest config credentials now request =
    request {
        requestHeaders =
            [ ("host", hostHeader config)
            , ("x-amz-content-sha256", payloadHash)
            , ("x-amz-date", amzDate)
            , ("authorization", authorization)
            ]
                <> [(name, value) | (name, value) <- requestHeaders request, name /= "host"]
        }
    where
        amzDate = T.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
        dateStamp = T.take 8 amzDate
        payloadHash = hexDigest (requestBody request)
        (path, query) = case T.breakOn "?" (requestTarget request) of
            (path', rest) -> (path', T.drop 1 rest)
        canonicalRequest =
            T.intercalate
                "\n"
                [ requestMethod request
                , canonicalUri path
                , canonicalQuery query
                , "host:" <> hostHeader config
                , "x-amz-content-sha256:" <> payloadHash
                , "x-amz-date:" <> amzDate
                , ""
                , "host;x-amz-content-sha256;x-amz-date"
                , payloadHash
                ]
        scope = dateStamp <> "/" <> s3Region config <> "/s3/aws4_request"
        stringToSign =
            T.intercalate
                "\n"
                [ "AWS4-HMAC-SHA256"
                , amzDate
                , scope
                , hexDigest (TE.encodeUtf8 canonicalRequest)
                ]
        signingKey =
            foldl'
                hmac
                (BA.convert (TE.encodeUtf8 ("AWS4" <> secretText)) :: ByteString)
                [dateStamp, s3Region config, "s3", "aws4_request"]
        secretText = TE.decodeUtf8 (BA.convert (secretAccessKey credentials))
        signature = hexBytes (hmac signingKey stringToSign)
        authorization =
            "AWS4-HMAC-SHA256 Credential="
                <> accessKeyId credentials
                <> "/"
                <> scope
                <> ", SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature="
                <> signature
        hmac key message =
            BA.convert
                ( HMAC.hmac key (TE.encodeUtf8 message)
                    :: HMAC.HMAC Hash.SHA256
                )


hostHeader :: S3Config -> Text
hostHeader config = s3Host config <> maybe "" (\port -> ":" <> T.show port) (s3Port config)


hexDigest :: ByteString -> Text
hexDigest = hexBytes . BA.convert . Hash.hashWith Hash.SHA256


hexBytes :: ByteString -> Text
hexBytes = TE.decodeUtf8 . convertToBase Base16


canonicalUri :: Text -> Text
canonicalUri = T.intercalate "/" . map uriEncode . T.splitOn "/"


canonicalQuery :: Text -> Text
canonicalQuery query
    | T.null query = ""
    | otherwise =
        T.intercalate "&"
            . sortOn id
            . map pair
            $ T.splitOn "&" query
    where
        pair part = case T.breakOn "=" part of
            (name, rest) -> uriEncode name <> "=" <> uriEncode (T.drop 1 rest)


uriEncode :: Text -> Text
uriEncode =
    T.concatMap \c ->
        if unreserved c
            then T.singleton c
            else
                T.concat
                    ( map
                        (\byte -> "%" <> T.toUpper (hexBytes (BS.singleton byte)))
                        (BS.unpack (TE.encodeUtf8 (T.singleton c)))
                    )
    where
        unreserved c = isAlphaNum c || c `elem` ("-_.~" :: String)
