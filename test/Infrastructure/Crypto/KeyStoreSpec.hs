-- | 鍵の置き場（9.8.2）：大きさの検査・未登録の区別と、テストが OS の資格情報ストアに触れないこと。
module Infrastructure.Crypto.KeyStoreSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM)
import Data.ByteArray (ScrubbedBytes)
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.UUID.Types (UUID)
import System.FilePath (takeFileName)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.UUID.Types qualified as UUID

import Infrastructure.Crypto.KeyStore
import Support.SourceFiles (haskellFiles)
import Support.Store (memoryKeyStore, testPeer)


repository :: UUID
repository = UUID.fromWords64 0x0194d0aa5b1e7c3d 0x0000000000000001


bytes :: Int -> ScrubbedBytes
bytes n = BA.pack (replicate n 7)


-- | 元の置き場から読んだ回数を数える置き場。
counting :: IO (KeyStore, IORef Int)
counting = do
    real <- memoryKeyStore
    fetches <- newIORef 0
    pure (real {fetchSecret = \name -> modifyIORef' fetches (+ 1) >> fetchSecret real name}, fetches)


-- | 置き場の値をそのまま返す（大きさの検査を通らない値を作るため）。
storing :: ScrubbedBytes -> KeyStore
storing value = KeyStore (\_ -> pure (Right (Just value))) (\_ _ -> pure (Right ()))


spec :: Spec
spec = describe "KeyStore 9.8.2" $ do
    describe "9.10.3 検証を副作用の前に置く（溜めてから確定する置き場）" $ do
        it "keeps writes away from the real store until committed, and reads them back meanwhile" $ do
            real <- memoryKeyStore
            (staged, commit) <- stagedKeyStore real
            writeKey staged repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
            fmap (fmap BA.unpack) <$> readKey staged repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 7))
            fmap (fmap BA.unpack) <$> readKey real repository testPeer SigningKey `shouldReturn` Right Nothing
            commit `shouldReturn` Right ()
            fmap (fmap BA.unpack) <$> readKey real repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 7))
        it "reads through to the real store for what it has not written" $ do
            real <- memoryKeyStore
            writeKey real repository testPeer ExchangeKey (bytes 32) `shouldReturn` Right ()
            (staged, _) <- stagedKeyStore real
            fmap (fmap BA.unpack) <$> readKey staged repository testPeer ExchangeKey
                `shouldReturn` Right (Just (replicate 32 7))
    describe "12.4 読込の間に同じ鍵を何度も読まない（覚える置き場）" $ do
        it "reads each key from the real store once" $ do
            (real, fetches) <- counting
            writeKey real repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
            writeIORef fetches 0
            keys <- rememberingKeyStore real
            for_ [1 :: Int .. 3] \_ ->
                fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
                    `shouldReturn` Right (Just (replicate 32 7))
            readIORef fetches `shouldReturn` 1
        it "remembers that a key was missing: asks once, and keeps judging by that first answer" $ do
            (real, fetches) <- counting
            keys <- rememberingKeyStore real
            for_ [1 :: Int .. 3] \_ ->
                fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
            readIORef fetches `shouldReturn` 1
            -- 使う間に別の処理が登録しても、この置き場ではないままとして判断する（ないはずの鍵で受け入れない側）
            writeKey real repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
            writeIORef fetches 0
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
            readIORef fetches `shouldReturn` 0
            -- 次の読込（新しい置き場）は登録された鍵で判断する
            fresh <- rememberingKeyStore real
            fmap (fmap BA.unpack) <$> readKey fresh repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 7))
        it "asks once, and agrees on one answer, for a key read at the same time by several threads" $ do
            answers <- newIORef (0 :: Int)
            let
                -- 問い合わせるたびに違う値を返す置き場（読込の途中で鍵が変わる状況）
                changing =
                    KeyStore {
                        fetchSecret = \_ -> do
                            n <- atomicModifyIORef' answers \k -> (k + 1, k + 1)
                            threadDelay 1000
                            pure (Right (Just (BA.pack (replicate 32 (fromIntegral n)))))
                        , storeSecret = \_ _ -> pure (Right ())
                        }
            keys <- rememberingKeyStore changing
            done <- forM [1 :: Int .. 8] \_ -> do
                result <- newEmptyMVar
                _ <- forkIO (readKey keys repository testPeer SigningKey >>= putMVar result)
                pure result
            seen <- traverse takeMVar done
            later <- readKey keys repository testPeer SigningKey
            map (fmap (fmap BA.unpack)) (later : seen) `shouldSatisfy` \case
                first : rest -> all (== first) rest
                [] -> False
            readIORef answers `shouldReturn` 1
        it "does not remember a failure of the store" $ do
            failing <- newIORef True
            real <- memoryKeyStore
            writeKey real repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
            let
                flaky =
                    real {
                        fetchSecret = \name ->
                            readIORef failing >>= \case
                                True -> pure (Left KeyStoreUnavailable)
                                False -> fetchSecret real name
                        }
            keys <- rememberingKeyStore flaky
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
                `shouldReturn` Left KeyStoreUnavailable
            writeIORef failing False
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 7))
        it "writes through to the real store and reads back a key first found missing" $ do
            real <- memoryKeyStore
            keys <- rememberingKeyStore real
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
            writeKey keys repository testPeer SigningKey (BA.pack (replicate 32 9)) `shouldReturn` Right ()
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 9))
            fmap (fmap BA.unpack) <$> readKey real repository testPeer SigningKey
                `shouldReturn` Right (Just (replicate 32 9))
    it "reads back what it wrote, by book, device and slot" $ do
        keys <- memoryKeyStore
        writeKey keys repository testPeer SigningKey (bytes 32) `shouldReturn` Right ()
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey
            `shouldReturn` Right (Just (replicate 32 7))
    it "NFR-SEC-010 9.8.2 never replaces a registered key with another value" $
        for_ [RootKey, SigningKey, ExchangeKey, DataKey 1, EvidenceKey 1, TrustedSigner repository 1] \slot -> do
            keys <- memoryKeyStore
            writeKey keys repository testPeer slot (bytes 32) `shouldReturn` Right ()
            writeKey keys repository testPeer slot (BA.replicate 32 9) `shouldReturn` Left KeyAlreadyRegistered
            writeKey keys repository testPeer slot (bytes 32) `shouldReturn` Right ()
            fmap (fmap BA.unpack) <$> readKey keys repository testPeer slot
                `shouldReturn` Right (Just (replicate 32 7))
    it "tells an unregistered key from a failure of the store" $ do
        keys <- memoryKeyStore
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer RootKey `shouldReturn` Right Nothing
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer (DataKey 2) `shouldReturn` Right Nothing
    it "refuses to write a key that is not 256 bits, leaving nothing behind" $ do
        keys <- memoryKeyStore
        writeKey keys repository testPeer SigningKey (bytes 31) `shouldReturn` Left InvalidKeySize
        writeKey keys repository testPeer SigningKey (bytes 33) `shouldReturn` Left InvalidKeySize
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
    it "refuses a stored value that is not 256 bits" $ do
        fmap (fmap BA.unpack) <$> readKey (storing (bytes 31)) repository testPeer SigningKey
            `shouldReturn` Left InvalidKeySize
        fmap (fmap BA.unpack) <$> readKey (storing (bytes 32)) repository testPeer SigningKey
            `shouldReturn` Right (Just (replicate 32 7))
    it "FR-STG-007 stores a variable-length storage credential apart from keys" $ do
        keys <- memoryKeyStore
        writeCredential keys repository testPeer "storage/abc123" (bytes 40) `shouldReturn` Right ()
        fmap (fmap BA.unpack) <$> readCredential keys repository testPeer "storage/abc123"
            `shouldReturn` Right (Just (replicate 40 7))
        -- 鍵のスロットとは混ざらない
        fmap (fmap BA.unpack) <$> readKey keys repository testPeer SigningKey `shouldReturn` Right Nothing
        fmap (fmap BA.unpack) <$> readCredential keys repository testPeer "storage/other"
            `shouldReturn` Right Nothing
    it "FR-STG-007 refuses empty, oversized or badly named credentials" $ do
        keys <- memoryKeyStore
        writeCredential keys repository testPeer "storage/abc" (bytes 0) `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "storage/abc" (bytes 4097)
            `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "../escape" (bytes 40) `shouldReturn` Left InvalidKeySize
        writeCredential keys repository testPeer "Storage/ABC" (bytes 40) `shouldReturn` Left InvalidKeySize
        readCredential keys repository testPeer "../escape" `shouldReturn` Left InvalidKeySize
    it "is never the OS credential store in tests and benchmarks (they must not touch the host)" $ do
        files <- concat <$> mapM haskellFiles ["test", "bench"]
        length files `shouldSatisfy` (> 10)
        found <- forM [f | f <- files, takeFileName f /= "KeyStoreSpec.hs"] \file -> do
            source <- TE.decodeUtf8Lenient <$> BS.readFile file
            pure [file | T.pack "osKeyStore" `T.isInfixOf` source]
        concat found `shouldBe` []
