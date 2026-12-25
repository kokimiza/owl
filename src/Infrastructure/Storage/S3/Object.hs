-- | オブジェクトの読み書きと、保持の設定の確認。
module Infrastructure.Storage.S3.Object
    ( validKey
    , objectTarget
    , send
    , statusError
    , putObject
    , getObject
    , deleteObject
    , headObject
    , listObjects
    , checkRetention
    )
where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isDigit)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Data.ByteString qualified as BS
import Data.Text qualified as T

import Infrastructure.Storage.Local (StorageError (..))
import Infrastructure.Storage.S3.Config
import Infrastructure.Storage.S3.Listing
import Infrastructure.Storage.S3.Signature

import Domain.Storage qualified as S


-- 操作 -------------------------------------------------------------------------

validKey :: Text -> Bool
validKey key =
    not (T.null key)
        && T.length key <= 512
        && not (T.isPrefixOf "/" key)
        && not (T.isInfixOf ".." key)
        && not (T.isInfixOf "//" key)
        && T.all (\c -> isAlphaNum c || c `elem` ("-_.~/" :: String)) key


objectTarget :: S3Config -> Text -> Text
objectTarget config key = "/" <> s3Bucket config <> "/" <> s3Prefix config <> key


send
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> S3Request
    -> IO (Either StorageError S3Response)
send transport config credentials now request =
    sendRequest transport (signRequest config credentials now request)


-- | 状態コードを保存先の失敗に写す。本文は表示にも記録にも使わない。
statusError :: Int -> Maybe StorageError
statusError status
    | status >= 200 && status < 300 = Nothing
    | status == 403 || status == 401 = Just PermissionDenied
    | status == 404 = Just ObjectMissing
    | status == 507 = Just StorageFull
    | otherwise = Just ProviderFailure


putObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> ByteString
    -> IO (Either StorageError ())
putObject transport config credentials now key body
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "PUT" (objectTarget config key) [] body)
        pure (response >>= maybe (Right ()) Left . statusError . responseStatus)


getObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> IO (Either StorageError ByteString)
getObject transport config credentials now key
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "GET" (objectTarget config key) [] "")
        pure
            ( response >>= \r ->
                maybe (Right (responseBody r)) Left (statusError (responseStatus r))
            )


{- | オブジェクトを消す。既になければ成功とみなす（やり直せる）。
版を残す設定のバケットでは、過去の版はこの操作では消えない（docs/redaction.md）。
-}
deleteObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> IO (Either StorageError ())
deleteObject transport config credentials now key
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "DELETE" (objectTarget config key) [] "")
        pure case response >>= maybe (Right ()) Left . statusError . responseStatus of
            Left ObjectMissing -> Right ()
            other -> other


-- | 存在と大きさ。大きさが読めなければ失敗として扱う（0 と取り違えない）。
headObject
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> Text
    -> IO (Either StorageError Integer)
headObject transport config credentials now key
    | not (validKey key) = pure (Left ProviderFailure)
    | otherwise = do
        response <-
            send transport config credentials now (S3Request "HEAD" (objectTarget config key) [] "")
        pure
            ( response >>= \r ->
                case statusError (responseStatus r) of
                    Just problem -> Left problem
                    Nothing ->
                        case lookup "content-length" (responseHeaders r) >>= readInteger of
                            Just size -> Right size
                            Nothing -> Left ProviderFailure
            )
    where
        readInteger text
            | not (T.null text) && T.all isDigit text = Just (read (T.unpack text))
            | otherwise = Nothing


-- | prefix の下のオブジェクト（キーと大きさ）。続きがあれば辿る（上限付き）。
listObjects
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> IO (Either StorageError [(Text, Integer)])
listObjects transport config credentials now = go Nothing (0 :: Int) []
    where
        go token pages gathered
            | pages >= 100 = pure (Left ProviderFailure)
            | otherwise = do
                let
                    query =
                        "list-type=2&prefix="
                            <> uriEncode (s3Prefix config)
                            <> maybe "" (\t -> "&continuation-token=" <> uriEncode t) token
                    target = "/" <> s3Bucket config <> "?" <> query
                response <-
                    send transport config credentials now (S3Request "GET" target [] "")
                case response >>= \r ->
                    maybe (Right (responseBody r)) Left (statusError (responseStatus r)) of
                    Left problem -> pure (Left problem)
                    Right body -> do
                        let
                            entries =
                                [ (key, size)
                                | (fullKey, size) <- parseList body
                                , Just key <- [T.stripPrefix (s3Prefix config) fullKey]
                                , not (T.null key)
                                ]
                            next =
                                if "<IsTruncated>true</IsTruncated>" `BS.isInfixOf` body
                                    then xmlText "NextContinuationToken" body
                                    else Nothing
                        case next of
                            Just token' -> go (Just token') (pages + 1) (gathered <> entries)
                            Nothing -> pure (Right (gathered <> entries))


{- | 保持機能の確認（ST5）。バージョニングが有効と確認できたときだけ確認済みとし、
読めない・権限がない場合は未確認として返す（適合とは判定しない）。
-}
checkRetention
    :: S3Transport
    -> S3Config
    -> S3Credentials
    -> UTCTime
    -> IO (Either StorageError [S.RetentionFeature])
checkRetention transport config credentials now = do
    response <-
        send
            transport
            config
            credentials
            now
            (S3Request "GET" ("/" <> s3Bucket config <> "?versioning=") [] "")
    pure
        ( Right
            [ S.RetentionFeature
                S.Versioning
                ( case response of
                    Right r
                        | responseStatus r >= 200
                        , responseStatus r < 300
                        , "<Status>Enabled</Status>" `BS.isInfixOf` responseBody r ->
                            S.ConfirmedAt now
                    _ -> S.Unconfirmed
                )
            ]
        )
