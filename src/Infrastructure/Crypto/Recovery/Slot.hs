-- | 復旧で読み書きする鍵の置き場所（設計書 9.8.5）。
module Infrastructure.Crypto.Recovery.Slot
    ( saveSlot
    , requiredSlot
    , freshSlot
    )
where

import Control.Monad (unless)
import Control.Monad.Except (ExceptT (..), throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.ByteArray (ScrubbedBytes)
import Data.UUID.Types (UUID)

import Data.ByteArray qualified as BA

import Infrastructure.Crypto.KeyStore


saveSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ScrubbedBytes -> ExceptT String IO ()
saveSlot keys repo peer slot value = do
    before <-
        ExceptT
            (fmap (either (const (Left "E-CRY-001 KeyStoreUnavailable")) Right) (readKey keys repo peer slot))
    case before of
        Just old -> unless (BA.constEq old value) (throwError "既に異なる鍵が登録されている")
        Nothing ->
            ExceptT
                ( fmap
                    (either (const (Left "E-CRY-001 KeyStoreUnavailable")) Right)
                    (writeKey keys repo peer slot value)
                )


requiredSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ExceptT String IO ScrubbedBytes
requiredSlot keys repo peer slot =
    liftIO (readKey keys repo peer slot) >>= \case
        Left _ -> throwError "E-CRY-001 KeyStoreUnavailable"
        Right Nothing -> throwError "帳簿の鍵がこの端末に登録されていない"
        Right (Just key) -> pure key


-- | 既に登録されていればそれを、なければ新しく作って登録する（中断した更新の再実行）。
freshSlot :: KeyStore -> UUID -> UUID -> KeySlot -> ExceptT String IO ScrubbedBytes
freshSlot keys repo peer slot =
    liftIO (readKey keys repo peer slot) >>= \case
        Left _ -> throwError "E-CRY-001 KeyStoreUnavailable"
        Right (Just key) -> pure key
        Right Nothing -> do
            key <- liftIO (getRandomBytes 32)
            saveSlot keys repo peer slot key
            pure key
