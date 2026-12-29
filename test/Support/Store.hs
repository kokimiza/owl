{- | 保存のテストの補助：テストの端末・鍵の置き場と、保存された Tx の数。
テストの鍵はすべてメモリ上の置き場（'testKeys'）に置き、OS の資格情報ストアに触れない。
-}
module Support.Store
    ( testPeer
    , testKeys
    , memoryKeyStore
    , deviceKeyStore
    , withOwnCheckpoints
    , otherPeer
    , storedTxCount
    , registerTestKeys
    , registerRenewedKeys
    , initializeTestBook
    , saveHistory
    , sealTx
    , sealObject
    )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value)
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

import Data.ByteArray qualified as BA
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID
import Steady.Ed25519 qualified as Ed

import Domain.Book (BookId, TxHeader (..))
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (..))
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (canonicalJson)
import Infrastructure.Codec.Redactable (SealedBody (..), newSaltSeed, sealBody)
import Infrastructure.Crypto.KeyStore
import Infrastructure.Store.Identity (identityFile)
import Infrastructure.Store.Initialize (initializeBook)
import Infrastructure.Store.Object (encodeObject, objectFiles)
import Infrastructure.Store.Tx (appendTx)
import Support.History (History (..))


testPeer, otherPeer :: UUID
testPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e6f
otherPeer = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x9e2f1a2b3c4d5e70


{- | 'testKeys' と鍵を共有し、Manifest の控えだけは自分で持つ置き場（一台の端末の資格情報ストア。9.4.3）。
決定的な履歴は帳簿の ID が同じなので、控えを共有すると、並列のテストの間で巻き戻しに見えてしまう。
-}
deviceKeyStore :: IO KeyStore
deviceKeyStore = withOwnCheckpoints testKeys


-- | 鍵は @shared@ と共有し、Manifest の控えだけは自分で（何もない状態から）持つ置き場。
withOwnCheckpoints :: KeyStore -> IO KeyStore
withOwnCheckpoints shared = do
    own <- memoryKeyStore
    let
        placeOf name = if isCheckpoint name then own else shared
    pure
        KeyStore {
            fetchSecret = \name -> fetchSecret (placeOf name) name
            , storeSecret = \name bytes -> storeSecret (placeOf name) name bytes
            }


isCheckpoint :: String -> Bool
isCheckpoint name = "/manifest" `isSuffixOf` name || "/credential/witness" `isSuffixOf` name


-- | テストの間だけ使う、メモリ上の鍵の置き場。プロセスが終われば消える。
memoryKeyStore :: IO KeyStore
memoryKeyStore = do
    secrets <- newIORef Map.empty
    pure
        KeyStore {
            fetchSecret = \name -> Right . Map.lookup name <$> readIORef secrets
            , storeSecret = \name bytes -> Right <$> atomicModifyIORef' secrets (\m -> (Map.insert name bytes m, ()))
            }


{- | すべてのテストで共有する鍵の置き場。鍵の名前は帳簿の ID（毎回新しい UUID）を含むので、テストの間で混ざらない。
Manifest の控えは覚えない（決定的な履歴の間で混ざる。控えを使うテストは 'deviceKeyStore'）。
ponytail: テストだけの大域の値。テストごとに置き場を渡すのは、呼び出しの数に見合わない。
-}
testKeys :: KeyStore
testKeys = unsafePerformIO do
    shared <- memoryKeyStore
    pure
        shared {
            storeSecret = \name bytes -> if isCheckpoint name then pure (Right ()) else storeSecret shared name bytes
            }
{-# NOINLINE testKeys #-}


{- | Tx の body（抹消できる値を戻した形）を保存の手順と同じ形に封をし、'TxDigest' と一緒に返す。
ソルトは毎回新しいので、同じ body でも 'TxDigest' は変わる（9.15.3）。
-}
sealTx :: KeyStore -> UUID -> UUID -> BookId -> Value -> IO (TxDigest, LBS.ByteString)
sealTx keys signer objectId book body = do
    sealed <- (`sealBody` body) <$> newSaltSeed
    bytes <- encodeObject keys signer objectId book "Tx" sealed >>= either fail pure
    pure (sha256 (LBS.toStrict (canonicalJson (signedBody sealed))), bytes)


-- | 種類を選んで封をする（Tx 以外にも使う）。
sealObject :: KeyStore -> UUID -> UUID -> BookId -> Text -> Value -> IO LBS.ByteString
sealObject keys signer objectId book kind body = do
    sealed <- (`sealBody` body) <$> newSaltSeed
    encodeObject keys signer objectId book kind sealed >>= either fail pure


-- | 記録した Tx の数。記録のある帳簿では記録のファイル、ない帳簿では保存オブジェクトを数える。
storedTxCount :: FilePath -> IO Int
storedTxCount root = do
    let
        commits = root </> "record" </> "commits"
    present <- doesDirectoryExist commits
    if present then length <$> listDirectory commits else length <$> objectFiles root


{- | 既存の決定的な履歴を複数の端末で再生するためのテスト専用鍵。
決定的な履歴は帳簿の ID が同じなので、並列のテストが同じ帳簿の鍵を同時に登録する。「なければ作る」を排他にして、
一方が作った鍵を他方が別の値で上書きしないようにする。
-}
registerTestKeys :: BookId -> IO ()
registerTestKeys book = withMVar registration (const (registerUnlocked book))


registration :: MVar ()
registration = unsafePerformIO (newMVar ())
{-# NOINLINE registration #-}


registerUnlocked :: BookId -> IO ()
registerUnlocked (Id repository) = do
    let
        peers = [testPeer, otherPeer]
    dek <- ensure testPeer (DataKey 1)
    for_ peers \peer -> do
        save peer (DataKey 1) dek
        for_ peers \author -> do
            seed <- ensure author SigningKey
            CryptoPassed secret <- pure (Ed.secretKey seed)
            save peer (TrustedSigner author 1) (BA.convert (Ed.toPublic secret))
    where
        save peer slot key = writeKey testKeys repository peer slot key >>= either (fail . show) pure
        ensure peer slot =
            readKey testKeys repository peer slot >>= \case
                Left e -> fail (show e)
                Right (Just key) -> pure key
                Right Nothing -> do
                    key <- getRandomBytes 32
                    save peer slot key
                    pure key


-- | 記録するイベントに鍵の更新があれば、その版の鍵を先に登録する（実際の更新も、鍵を作ってから記録する。9.8.4）。
registerRenewedKeys :: BookId -> [DomainEvent] -> IO ()
registerRenewedKeys (Id repository) events =
    for_ [version | MembershipEvent (DataKeyRotated version) <- events] \version ->
        withMVar registration \() ->
            readKey testKeys repository testPeer (DataKey version) >>= \case
                Right Nothing -> do
                    key <- getRandomBytes 32
                    for_ [testPeer, otherPeer] \peer ->
                        writeKey testKeys repository peer (DataKey version) key >>= either (fail . show) pure
                _ -> pure ()


initializeTestBook :: UUID -> FilePath -> IO ()
initializeTestBook peer root = do
    exists <- doesFileExist (identityFile root)
    if exists
        then pure ()
        else
            initializeBook testKeys root peer (const (pure True)) >>= either (fail . show) pure


-- | 履歴の Tx を順に帳簿へ追記する（最初の Tx の前に帳簿の鍵を登録する）。
saveHistory :: FilePath -> History -> IO ()
saveHistory book h = do
    let
        txs = map (fmap toList) (historyTxs h)
    for_ (zip ([] : map (pure . txId . fst) txs) txs) \(tips, (x, es)) ->
        do
            if null tips then registerTestKeys (txBook x) else pure ()
            registerRenewedKeys (txBook x) es
            appendTx testKeys book testPeer tips x es >>= either (fail . show) (const (pure ()))
