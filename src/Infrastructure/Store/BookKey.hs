module Infrastructure.Store.BookKey (currentDataKey, sealLocator, validLocator) where

import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Word (Word32)
import Text.Read (readMaybe)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import Domain.Shared.Id (Id (..))
import Domain.Storage (SealedLocator (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Store.Object (currentKeyVersion)

import Infrastructure.Crypto qualified as Crypto


dataKeyAt :: OpenBook -> Word32 -> IO (Maybe ScrubbedBytes)
dataKeyAt b version = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) -> either (const Nothing) id <$> readKey (openedKeys b) repo (openedPeer b) (DataKey version)


currentDataKey :: OpenBook -> IO (Maybe (Word32, ScrubbedBytes))
currentDataKey b = case openedRepository b of
    Nothing -> pure Nothing
    Just (Id repo) ->
        currentKeyVersion (openedKeys b) repo (openedPeer b) >>= \case
            Left _ -> pure Nothing
            Right v -> fmap (v,) <$> dataKeyAt b v


-- | 所在には鍵の版を付ける。鍵の更新後も登録時の版で認証する。
sealLocator :: (Word32, ScrubbedBytes) -> ByteString -> IO (Maybe SealedLocator)
sealLocator (v, key) name =
    Crypto.seal key "owl/locator/1" name >>= \case
        Left _ -> pure Nothing
        Right (nonce, cipher) ->
            pure
                (Just (SealedLocator (T.show v <> "." <> TE.decodeUtf8 (convertToBase Base16 (nonce <> cipher)))))


-- | 復号した文字列をパスとして使わず、ID から導いた名前と一致する場合だけ読む。
validLocator :: OpenBook -> SealedLocator -> ByteString -> IO Bool
validLocator b (SealedLocator value) expected = case T.splitOn "." value of
    [version, sealed]
        | Just v <- readMaybe (T.unpack version)
        , Right bytes <- convertFromBase Base16 (TE.encodeUtf8 sealed) -> do
            let
                (nonce, cipher) = BS.splitAt 24 bytes
            key <- dataKeyAt b v
            pure (any (\k -> Crypto.open k nonce "owl/locator/1" cipher == Right expected) key)
    _ -> pure False
