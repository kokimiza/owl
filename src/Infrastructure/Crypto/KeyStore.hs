{-# LANGUAGE ForeignFunctionInterface #-}

{- | 帳簿・端末・用途ごとの 256 bit 鍵の置き場（9.8.2）。実際の置き場は OS の資格情報ストア（'osKeyStore'）。
置き場は関数のレコードで渡す（実装が二つある：OS のストアと、ホストを汚さないテスト用のメモリ上の置き場）。
鍵の大きさの検査と名前の付け方は置き場によらずここで行う。
-}
module Infrastructure.Crypto.KeyStore
    ( KeyStore (..)
    , KeySlot (..)
    , KeyStoreError (..)
    , osKeyStore
    , stagedKeyStore
    , rememberingKeyStore
    , readKey
    , writeKey
    , readCredential
    , writeCredential
    , maxCredentialBytes
    , readCheckpoint
    , writeCheckpoint
    , checkpointBytes
    )
where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.ByteArray (ScrubbedBytes)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.UUID.Types (UUID)
import Data.Word (Word32, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)

import Data.ByteArray qualified as BA
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID


data KeySlot
    = RootKey
    | SigningKey
    | ExchangeKey
    | DataKey Word32
    | EvidenceKey Word32
    | TrustedSigner UUID Word32
    | -- | 記録の鍵。番号ではなく、鍵の中身から計算した名前で引く
      RecordKeyNamed ByteString
    deriving stock (Eq, Show)


data KeyStoreError
    = KeyStoreUnavailable
    | InvalidKeySize
    | -- | その名前に、違う値の鍵が既にある
      KeyAlreadyRegistered
    deriving stock (Eq, Show)


target :: UUID -> UUID -> KeySlot -> String
target repository peer slot =
    "owl/1/" <> UUID.toString repository <> "/" <> UUID.toString peer <> "/" <> case slot of
        RootKey -> "root"
        SigningKey -> "sign"
        ExchangeKey -> "exchange"
        DataKey n -> "dek/" <> show n
        EvidenceKey n -> "eek/" <> show n
        TrustedSigner author epoch -> "trusted/" <> UUID.toString author <> "/" <> show epoch
        RecordKeyNamed name -> "record/" <> BC.unpack (convertToBase Base16 name)


foreign import ccall safe "owl_secret_read"
    nativeRead :: CString -> Ptr Word8 -> CInt -> Ptr CInt -> IO CInt


foreign import ccall safe "owl_secret_write" nativeWrite :: CString -> Ptr Word8 -> CInt -> IO CInt


-- | 保存先の認証情報の上限（バイト）。OS の資格情報ストアの上限より十分小さい。
maxCredentialBytes :: Int
maxCredentialBytes = 4096


-- | 鍵の置き場：名前（'target'）ごとに 32 バイトの値を読み書きする。未登録は @Right Nothing@。
data KeyStore = KeyStore {
    fetchSecret :: String -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
    , storeSecret :: String -> ScrubbedBytes -> IO (Either KeyStoreError ())
    }


{- | 書込を手元に溜める置き場と、溜めた書込を元の置き場へ書く確定（9.10.3）。
読込は溜めたものを先に見て、なければ元の置き場を見る。検証を終えるまで元の置き場を変えないために使う。
-}
stagedKeyStore :: KeyStore -> IO (KeyStore, IO (Either KeyStoreError ()))
stagedKeyStore real = do
    staged <- newIORef Map.empty
    let
        fetch name =
            Map.lookup name <$> readIORef staged >>= \case
                Just bytes -> pure (Right (Just bytes))
                Nothing -> fetchSecret real name
        store name bytes = Right <$> modifyIORef' staged (Map.insert name bytes)
        -- 一つでも書けなければそこで止める。書けた分は残るが、同じ値を書き直すだけなので再実行で揃う
        commit = do
            entries <- Map.toList <$> readIORef staged
            runExceptT (traverse_ (ExceptT . uncurry (storeSecret real)) entries)
    pure (KeyStore fetch store, commit)


{- | 読んだ鍵を覚えておく置き場。帳簿の読込のように、同じ鍵をオブジェクトの数だけ読む処理で、
OS の資格情報ストアへの問い合わせを鍵ごとに一度にする（設計書 12.4）。

この置き場を使う間は、それぞれの鍵について最初に読んだ答え（値があること・ないこと）で判断する。
復号は複数のコアで同時に行うので、問い合わせは一つずつにし、同じ鍵を同時に何度も問い合わせない。
ないことも覚えるので、登録されていない署名者をオブジェクトの数だけ問い合わせない。問い合わせの失敗は覚えない（次に読むときに問い合わせ直す）。

鍵ごとの答えを最初に読んだ時点で固定するので、使う間に鍵が登録されると、覚えた鍵と覚えていない鍵の時点がずれる。
鍵の置き場は版・Epoch ごとの鍵を足すだけで、登録した鍵を別の値に置き換えない（鍵の更新は新しい版を足す。9.8.4）。
置き換えるのは Manifest の控え（'readCheckpoint'）だけで、覚えた控えが古くても誤った判断にはならない（9.4.3）。
そのため、ずれは「後から足された鍵を、まだないとして判断する」ことに限られ、その鍵が必要なオブジェクトは
検証できずに拒否される（読み直せば足された鍵で判断する）。ないはずの鍵で受け入れることは起きない。

書込は元の置き場へ書き、書けたら覚えた答えもその値にする（この置き場を使う処理自身が書いた鍵は、以後その値で判断する）。
覚えた鍵はこの置き場を手放すまでメモリに残る。
-}
rememberingKeyStore :: KeyStore -> IO KeyStore
rememberingKeyStore real = do
    remembered <- newIORef Map.empty
    asking <- newMVar ()
    let
        recall name = Map.lookup name <$> readIORef remembered
        fetch name = recall name >>= maybe (withMVar asking \() -> ask name) (pure . Right)
        -- 待っている間にほかのスレッドが覚えていれば、それを使う
        ask name =
            recall name >>= \case
                Just answer -> pure (Right answer)
                Nothing ->
                    fetchSecret real name >>= \case
                        Right answer ->
                            -- 先に覚えた答えがあればそれを採る（同時に読んだ処理と答えをそろえる）
                            Right
                                <$> atomicModifyIORef' remembered \m -> case Map.lookup name m of
                                    Just earlier -> (m, earlier)
                                    Nothing -> (Map.insert name answer m, answer)
                        Left e -> pure (Left e)
        store name bytes = do
            stored <- storeSecret real name bytes
            atomicModifyIORef' remembered \m -> case stored of
                Right () -> (Map.insert name (Just bytes) m, ())
                Left _ -> (Map.delete name m, ())
            pure stored
    pure (KeyStore fetch store)


-- | OS の資格情報ストア（Windows の資格情報マネージャー・macOS のキーチェーン・Secret Service）。
osKeyStore :: KeyStore
osKeyStore =
    KeyStore {
        fetchSecret = \name -> withCString name \c -> alloca \lenPtr -> do
            ((status, len), bytes) <-
                BA.allocRet maxCredentialBytes \buffer -> do
                    status <- nativeRead c buffer (fromIntegral maxCredentialBytes) lenPtr
                    len <- peek lenPtr
                    pure (status, fromIntegral len)
            pure case status of
                1
                    | len >= 0 && len <= maxCredentialBytes ->
                        Right (Just (BA.take len bytes))
                0 -> Right Nothing
                _ -> Left KeyStoreUnavailable
        , storeSecret = \name bytes -> withCString name \c -> do
            status <-
                BA.withByteArray bytes \buffer ->
                    nativeWrite c buffer (fromIntegral (BA.length bytes))
            pure (if status == 1 then Right () else Left KeyStoreUnavailable)
        }


-- | 未登録とストア自体の失敗を区別する。読み出し先は消去可能なメモリに限る。
readKey :: KeyStore -> UUID -> UUID -> KeySlot -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readKey keys repository peer slot =
    fetchSecret keys (target repository peer slot) >>= \case
        Right (Just bytes) | BA.length bytes /= 32 -> pure (Left InvalidKeySize)
        result -> pure result


{- | 鍵を登録する。既に違う値の鍵があれば置き換えない（古い鍵を失うと、それで暗号化した記録を二度と読めない。
固定した署名公開鍵の差し替えは、なりすましになる。9.8.2）。同じ値なら何もしない。
-}
writeKey :: KeyStore -> UUID -> UUID -> KeySlot -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeKey keys repository peer slot bytes
    | BA.length bytes /= 32 = pure (Left InvalidKeySize)
    | otherwise =
        readKey keys repository peer slot >>= \case
            Right Nothing -> storeSecret keys (target repository peer slot) bytes
            Right (Just held) -> pure (if BA.constEq held bytes then Right () else Left KeyAlreadyRegistered)
            Left e -> pure (Left e)


{- | 保存先の認証情報（FR-STG-007）。鍵と同じ OS の資格情報ストアに、鍵とは別の名前で置く。
会計記録・Manifest・同期・ログ・平文の設定には書かない。端末間で共有しない
（名前は帳簿と端末を含む）。名前は小文字・数字・@/@・@-@ だけを受け付ける。
-}
readCredential
    :: KeyStore -> UUID -> UUID -> String -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readCredential keys repository peer label
    | validLabel label =
        fetchSecret keys (credentialTarget repository peer label) >>= \case
            Right (Just bytes)
                | BA.length bytes < 1 || BA.length bytes > maxCredentialBytes ->
                    pure (Left InvalidKeySize)
            result -> pure result
    | otherwise = pure (Left InvalidKeySize)


writeCredential
    :: KeyStore -> UUID -> UUID -> String -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeCredential keys repository peer label bytes
    | validLabel label
    , BA.length bytes >= 1 && BA.length bytes <= maxCredentialBytes =
        storeSecret keys (credentialTarget repository peer label) bytes
    | otherwise = pure (Left InvalidKeySize)


{- | 自端末が最後に書いた Manifest の控え（9.4.3）。帳簿のフォルダと一緒に巻き戻らないよう、鍵と同じ OS の資格情報ストアに、
鍵とは別の名前で置く。秘密ではない（番号とハッシュ）。鍵と違って、書くたびに置き換える。
-}
readCheckpoint :: KeyStore -> UUID -> UUID -> IO (Either KeyStoreError (Maybe ScrubbedBytes))
readCheckpoint keys repository peer =
    fetchSecret keys (checkpointTarget repository peer) >>= \case
        Right (Just bytes) | BA.length bytes /= checkpointBytes -> pure (Left InvalidKeySize)
        result -> pure result


writeCheckpoint :: KeyStore -> UUID -> UUID -> ScrubbedBytes -> IO (Either KeyStoreError ())
writeCheckpoint keys repository peer bytes
    | BA.length bytes /= checkpointBytes = pure (Left InvalidKeySize)
    | otherwise = storeSecret keys (checkpointTarget repository peer) bytes


-- | 控えの大きさ：Manifest の番号（8 バイト）と SHA-256（32 バイト）。
checkpointBytes :: Int
checkpointBytes = 40


checkpointTarget :: UUID -> UUID -> String
checkpointTarget repository peer =
    "owl/1/" <> UUID.toString repository <> "/" <> UUID.toString peer <> "/manifest"


credentialTarget :: UUID -> UUID -> String -> String
credentialTarget repository peer label =
    "owl/1/" <> UUID.toString repository <> "/" <> UUID.toString peer <> "/credential/" <> label


validLabel :: String -> Bool
validLabel label =
    not (null label)
        && length label <= 128
        && all (`elem` ("abcdefghijklmnopqrstuvwxyz0123456789/-" :: String)) label
        && take 1 label /= "/"
        && drop (length label - 1) label /= "/"
        && not ("//" `isInfixOf` label)
