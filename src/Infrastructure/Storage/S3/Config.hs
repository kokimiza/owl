-- | S3 互換の保存先の設定と認証情報。
module Infrastructure.Storage.S3.Config
    ( S3Config (..)
    , s3Endpoint
    , mkS3Config
    , s3Identity
    , s3Capabilities
    , s3Input
    , S3Credentials (..)
    , encodeCredentials
    , decodeCredentials
    )
where

import Data.Aeson (decodeStrict, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isDigit, isLower)
import Data.Text (Text)

import Data.ByteArray qualified as BA
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Domain.Shared.Digest (ObjectHash, digestHex, frameFields, sha256Text)

import Domain.Storage qualified as S


-- | S3 互換の接続先。認証情報を含めない（ST1）。
data S3Config = S3Config {
    s3Scheme :: Text
    , s3Host :: Text
    , s3Port :: Maybe Int
    , s3Region :: Text
    , s3Bucket :: Text
    , s3Prefix :: Text
    }
    deriving stock (Eq, Show)


s3Endpoint :: S3Config -> Text
s3Endpoint config =
    s3Scheme config
        <> "://"
        <> s3Host config
        <> maybe "" (\port -> ":" <> T.show port) (s3Port config)


{- | 接続先を読む。利用者情報・パス・クエリを含むエンドポイントは拒否する
（認証情報の混入と、保存先の取り違えを防ぐ）。
-}
mkS3Config :: Text -> Text -> Text -> Text -> Either Text S3Config
mkS3Config endpoint region bucket prefix = do
    (scheme, authority) <- case T.splitOn "://" endpoint of
        [scheme, authority]
            | scheme `elem` ["http", "https"]
            , not (T.null authority)
            , not (T.any (`elem` ("/@?# " :: String)) authority) ->
                Right (scheme, authority)
        _ -> Left "endpoint must be http(s)://host[:port]"
    (host, port) <- case T.splitOn ":" authority of
        [host] | validHost host -> Right (T.toLower host, Nothing)
        [host, portText]
            | validHost host
            , Just port <- readPort portText ->
                Right (T.toLower host, Just port)
        _ -> Left "endpoint host or port is invalid"
    if validRegion region then Right () else Left "region is invalid"
    if validBucket bucket then Right () else Left "bucket is invalid"
    normalized <- normalizePrefix prefix
    pure (S3Config scheme host port region bucket normalized)
    where
        validHost host =
            not (T.null host)
                && T.length host <= 253
                && T.all (\c -> isAlphaNum c || c `elem` ("-." :: String)) host
                && not (T.isPrefixOf "." host)
                && not (T.isSuffixOf "." host)
                && not (T.isInfixOf ".." host)
        readPort text
            | not (T.null text)
            , T.all isDigit text
            , let
                port = read (T.unpack text) :: Int
            , port >= 1 && port <= 65535 =
                Just port
            | otherwise = Nothing
        validRegion text =
            not (T.null text)
                && T.length text <= 64
                && T.all (\c -> isLower c || isDigit c || c == '-') text
        validBucket text =
            T.length text >= 3
                && T.length text <= 63
                && T.all (\c -> isLower c || isDigit c || c `elem` ("-." :: String)) text
                && maybe False (isAlphaNum . fst) (T.uncons text)
                && maybe False (isAlphaNum . snd) (T.unsnoc text)
                && not (T.isInfixOf ".." text)
        normalizePrefix text
            | T.null text = Right ""
            | T.isPrefixOf "/" text || T.isInfixOf ".." text || T.isInfixOf "//" text =
                Left "prefix is invalid"
            | T.isSuffixOf "/" text = Right text
            | otherwise = Right (text <> "/")


-- | 同じ保存先を同じものと判定する識別情報（ST6）。認証情報を含めない（ST1）。
s3Identity :: S3Config -> S.StorageIdentity
s3Identity config =
    case S.mkStorageIdentity token of
        Just identity -> identity
        Nothing -> error "s3 identity token is a hex digest"
    where
        token =
            digestHex
                ( sha256Text
                    ( frameFields
                        [ "owl/s3/1"
                        , s3Endpoint config
                        , s3Region config
                        , s3Bucket config
                        , s3Prefix config
                        ]
                    )
                    :: ObjectHash
                )


s3Capabilities :: Set.Set S.StorageOperation
s3Capabilities =
    Set.fromList
        [ S.ListObjects
        , S.ReadObject
        , S.WriteObject
        , S.VerifyObject
        , S.GetMetadata
        , S.CheckAvailability
        , S.CheckRetention
        , S.EnumerateCandidates
        ]


s3Input :: S3Config -> S.StorageInput
s3Input config =
    S.StorageInput
        S.ObjectStorage
        (s3Identity config)
        s3Capabilities
        [S.RetentionFeature S.Versioning S.Unconfirmed]


-- | 認証情報。秘密鍵は 'Show' でも出さない。
data S3Credentials = S3Credentials {
    accessKeyId :: Text
    , secretAccessKey :: ScrubbedBytes
    }
    deriving stock Eq


instance Show S3Credentials where
    show credentials = "S3Credentials " <> show (accessKeyId credentials) <> " <redacted>"


-- | OS の資格情報ストアへ置く形。平文の設定ファイルには書かない。
encodeCredentials :: S3Credentials -> ByteString
encodeCredentials credentials =
    LBS.toStrict
        ( encode
            ( object
                [ "accessKeyId" .= accessKeyId credentials
                , "secretAccessKey" .= Utf8.decodeUtf8 (BA.convert (secretAccessKey credentials))
                ]
            )
        )


decodeCredentials :: ByteString -> Maybe S3Credentials
decodeCredentials bytes = do
    value <- decodeStrict bytes
    (keyId, secret) <-
        parseMaybe
            ( withObject "credentials" \object' ->
                (,) <$> object' .: "accessKeyId" <*> object' .: "secretAccessKey"
            )
            value
    if T.null keyId || T.null secret || T.length keyId > 256 || T.length secret > 1024
        then Nothing
        else
            Just
                ( S3Credentials
                    keyId
                    (BA.convert (TE.encodeUtf8 secret) :: ScrubbedBytes)
                )
