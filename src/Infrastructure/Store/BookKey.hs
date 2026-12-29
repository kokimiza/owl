module Infrastructure.Store.BookKey
    ( currentDataKey
    , currentEvidenceKey
    , evidenceKeyAt
    , sealLocator
    , openLocator
    )
where

import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.Word (Word32)
import Eyrie (keyName)
import Text.Read (readMaybe)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Steady.Utf8 qualified as Utf8

import Domain.Book (bookMembership)
import Domain.Membership (membershipDataKeyVersion)
import Domain.Shared.Id (Id (..))
import Domain.Storage (SealedLocator (..))
import Infrastructure.Crypto.KeyStore
import Infrastructure.Lineage.Chronicle (Chronicle (..))
import Infrastructure.Lineage.KeyRing (Desk (..), originalKey)
import Infrastructure.OpenBook.Session (OpenBook (..))
import Infrastructure.Store.Object (currentKeyVersion)

import Infrastructure.Crypto qualified as Crypto


dataKeyAt :: OpenBook -> Word32 -> IO (Maybe ScrubbedBytes)
dataKeyAt b version = case (openedRepository b, openedChronicle b) of
    (Just book, Just chronicle) -> case Map.lookup version (keyVersions chronicle) >>= keyName of
        Just name ->
            either (const Nothing) id
                <$> originalKey (Desk book (Id (openedPeer b)) (openedKeys b)) name
        Nothing -> pure Nothing
    (Just (Id repo), Nothing) ->
        either (const Nothing) id <$> readKey (openedKeys b) repo (openedPeer b) (DataKey version)
    _ -> pure Nothing


currentDataKey :: OpenBook -> IO (Maybe (Word32, ScrubbedBytes))
currentDataKey b = case openedChronicle b of
    Just _ -> fmap (version,) <$> dataKeyAt b version
        where
            version = membershipDataKeyVersion (bookMembership (openedState b))
    Nothing -> case openedRepository b of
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
                (Just (SealedLocator (T.show v <> "." <> Utf8.decodeUtf8 (convertToBase Base16 (nonce <> cipher)))))


{- | 所在を復号する。走査で見つけた原本は正規名でない場所にあるため、
呼び出し側は相対パスとして厳しく確かめてから読むこと。
-}
openLocator :: OpenBook -> SealedLocator -> IO (Maybe ByteString)
openLocator b (SealedLocator value) = case T.splitOn "." value of
    [version, sealed]
        | Just v <- readMaybe (T.unpack version)
        , Right bytes <- convertFromBase Base16 (TE.encodeUtf8 sealed) -> do
            let
                (nonce, cipher) = BS.splitAt 24 bytes
            key <- dataKeyAt b v
            pure (key >>= \k -> either (const Nothing) Just (Crypto.open k nonce "owl/locator/1" cipher))
    _ -> pure Nothing


-- | 現在の EEK（原本の暗号化用、9.12.2）。版は DEK と同じ更新の数え方。
currentEvidenceKey :: OpenBook -> IO (Maybe (Word32, ScrubbedBytes))
currentEvidenceKey = currentDataKey


evidenceKeyAt :: OpenBook -> Word32 -> IO (Maybe ScrubbedBytes)
evidenceKeyAt b version = case openedChronicle b of
    Just _ -> dataKeyAt b version
    Nothing -> case openedRepository b of
        Nothing -> pure Nothing
        Just (Id repo) ->
            either (const Nothing) id
                <$> readKey (openedKeys b) repo (openedPeer b) (EvidenceKey version)
