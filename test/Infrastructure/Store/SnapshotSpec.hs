{- | 正本を一時点の状態として読み、その様子と末端で追記の判断を省く（設計書 9.5.1・9.6.1）と、
状態キャッシュを使ってよい条件（9.13.1）。
-}
module Infrastructure.Store.SnapshotSpec (spec) where

import Control.Monad (when)
import Data.ByteArray (ScrubbedBytes)
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (TxBody (..))
import Infrastructure.Codec.Redactable (newSaltSeed)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore (..), readKey)
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.Manifest (loadSeen, manifestAnnouncement, saveSeen)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.StateCache
import Infrastructure.Store.Tx
import Support.Fixtures (expectJust, lastOf)
import Support.History
import Support.Store (otherPeer, registerTestKeys, testKeys, testPeer)
import Support.TempDir (withTempDir)


type Saved = (TxHeader, [DomainEvent])


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


-- | 記録した順に、直前の末端を期待して保存する。
saveAll :: FilePath -> [Saved] -> IO ()
saveAll root txs = do
    for_ (take 1 txs) \(h, _) -> registerTestKeys (txBook h)
    for_ (zip ([] : map (pure . txId . fst) txs) txs) \(tips, (h, es)) ->
        appendTx testKeys root testPeer tips h es >>= either (fail . show) (const (pure ()))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


-- | 読み込んだ帳簿 @known@ に、末端 @tips@ を期待して追記する。
appendAfter
    :: FilePath
    -> StoredBook
    -> [Id 'KTx]
    -> TxHeader
    -> [DomainEvent]
    -> IO (Either StoreError (StoredBook, Word64, TxDigest))
appendAfter root known tips h es = do
    seed <- newSaltSeed
    appendKnown testKeys seed root testPeer known tips h es []


-- | 最後の @n@ 件を除いて保存し、除いたものと、保存した最後の Tx を返す。
savedBut :: Int -> FilePath -> History -> IO ([Saved], Id 'KTx)
savedBut n root h = do
    let
        txs = recordedTxs h
        (kept, rest) = splitAt (length txs - n) txs
    saveAll root kept
    previous <- lastOf "the transaction before the rest" kept
    pure (rest, txId (fst previous))


savedButLast :: FilePath -> History -> IO (Saved, Id 'KTx)
savedButLast root h =
    savedBut 1 root h >>= \case
        ([final], tip) -> pure (final, tip)
        other -> fail ("not one transaction left: " <> show (length (fst other)))


-- | 最初に鍵を読んだときに一度だけ @action@ を実行する置き場（読込の途中に別の処理が書く状況）。
interruptedBy :: IO () -> IO KeyStore
interruptedBy action = do
    fired <- newIORef False
    pure
        testKeys {
            fetchSecret = \name -> do
                first' <- atomicModifyIORef' fired (True,)
                if first' then pure () else action
                fetchSecret testKeys name
            }


-- | この端末だけが持つ状態キャッシュの鍵（自端末の署名鍵から導く）。
deviceCacheKey :: BookId -> IO ScrubbedBytes
deviceCacheKey book@(Id repo) =
    readKey testKeys repo testPeer SigningKey >>= \case
        Right (Just seed) -> pure (stateCacheKey seed book)
        other -> fail ("no signing key: " <> show other)


-- | 正本のすべての Tx を覆う、正しい状態キャッシュ（オブジェクトのファイルのハッシュを証明に置く）。
coveringCache :: FilePath -> StoredBook -> IO StateCache
coveringCache root stored = do
    attestations <-
        traverse
            (\t -> (stxObject t,) . Attestation . sha256 <$> BS.readFile (objectPath root (stxObject t)))
            (Map.elems (storedTxs stored))
    pure
        StateCache {
            cacheTips =
                Set.fromList
                    [ stxDigest t
                    | t <- Map.elems (storedTxs stored)
                    , txId (bodyHeader (stxBody t)) `elem` storedTips stored
                    ]
            , cacheTxs = Map.keysSet (storedTxs stored)
            , cacheState = storedState stored
            , cacheObjects = Map.fromList attestations
            }


bookIdOf :: StoredBook -> IO BookId
bookIdOf = expectJust "the book id" . storedBookId


fullState :: FilePath -> IO BookState
fullState root = storedState <$> (loadBookFull testKeys root testPeer >>= either (fail . show) pure)


tipDigest :: StoredBook -> IO TxDigest
tipDigest stored = do
    tip <- lastOf "a tip" (storedTips stored)
    stxDigest <$> expectJust "the tip transaction" (Map.lookup tip (storedTxs stored))


spec :: Spec
spec = parallel $ around withTempDir do
    describe "9.11 知らせる Manifest の番号とハッシュは、同じバイト列のもの" $ do
        it "announces the number and the hash of one manifest even when an append replaces it meanwhile" \root -> do
            h <- closingHistory
            ((final, events), tip) <- savedButLast root h
            old <- manifestAnnouncement testKeys root testPeer
            keys <- interruptedBy (() <$ appendTx testKeys root testPeer [tip] final events)
            announced <- manifestAnnouncement keys root testPeer
            new <- manifestAnnouncement testKeys root testPeer
            -- 割り込んだ追記が Manifest を実際に替えている
            (fst <$> new) `shouldSatisfy` (> (fst <$> old))
            announced `shouldSatisfy` (`elem` [old, new])

    describe "9.6.1 正本を一時点の状態として読む" $ do
        it "reads a consistent book even when another process appends while it is being read" \root -> do
            h <- closingHistory
            ((final, events), tip) <- savedButLast root h
            keys <- interruptedBy (() <$ appendTx testKeys root testPeer [tip] final events)
            stored <- loadBook keys root testPeer >>= either (fail . show) pure
            reportProblems (storedReport stored) `shouldBe` []
            storedTips stored `shouldBe` [txId final]
            Map.member (txId final) (storedTxs stored) `shouldBe` True
        it "describes the files and the manifest it read: the next append judges by them and succeeds" \root -> do
            h <- closingHistory
            (rest, tip) <- savedBut 2 root h
            ((middle, middleEvents), (final, events)) <- case rest of
                [a, b] -> pure (a, b)
                _ -> fail "not two transactions left"
            keys <- interruptedBy (() <$ appendTx testKeys root testPeer [tip] middle middleEvents)
            stored <- loadBook keys root testPeer >>= either (fail . show) pure
            -- 読込の途中の追記を見落としていれば、末端が違って Stale になる
            appendAfter root stored [txId middle] final events
                >>= either (fail . show) (\(appended, _, _) -> storedTips appended `shouldBe` [txId final])
            fullState root `shouldReturn` historyState h

    describe "9.14 読み込んだ正本で行う処理（バックアップの複製）も一時点のもの" $ do
        it "takes the result only when no one wrote while it ran; otherwise reads again and reruns it" \root -> do
            h <- closingHistory
            ((final, events), tip) <- savedButLast root h
            calls <- newIORef (0 :: Int)
            result <-
                withConsistentBook testKeys root testPeer \stored -> do
                    n <- atomicModifyIORef' calls \c -> (c + 1, c)
                    -- 一度目の処理の途中で、別の処理が追記する
                    when (n == 0) (() <$ appendTx testKeys root testPeer [tip] final events)
                    pure (storedTips stored)
            result `shouldBe` Right [txId final]
            readIORef calls `shouldReturn` 2
        it "runs the action once when no one writes" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            calls <- newIORef (0 :: Int)
            result <- withConsistentBook testKeys root testPeer \stored -> storedTips stored <$ modifyIORef' calls (+ 1)
            fmap length result `shouldBe` Right 1
            readIORef calls `shouldReturn` 1

    describe "9.5.1 追記は、様子と末端の両方が一致するときだけ読み直しを省く" $ do
        it
            "refuses as stale when the decision was based on other tips than the book's (the check is not vacuous)"
            \root -> do
                h <- closingHistory
                ((final, events), tip) <- savedButLast root h
                known <- loaded root
                appendAfter root known [] final events
                    >>= ( `shouldSatisfy`
                            \case
                                Left (Stale [] [t]) -> t == tip
                                _ -> False
                        )
        it "reads again when the given book was changed after it was read, and judges by the stored tips" \root -> do
            h <- closingHistory
            ((final, events), tip) <- savedButLast root h
            known <- loaded root
            let
                altered = known {storedLineage = Nothing}
            appendAfter root altered [tip] final events
                >>= either (fail . show) (\(appended, _, _) -> storedTips appended `shouldBe` [txId final])
        it "9.4.3 keeps the numbers another process recorded for other devices while the book was open" \root -> do
            h <- closingHistory
            ((final, events), tip) <- savedButLast root h
            known <- loaded root
            -- 同期の受信（ロックの中）が、他の端末の Manifest の番号を記録する
            saveSeen root (Map.insert otherPeer 7 (storedSeen known))
            (appended, number, _) <-
                appendAfter root known [tip] final events >>= either (fail . show) pure
            seen <- loadSeen root >>= expectJust "the recorded numbers"
            Map.lookup otherPeer seen `shouldBe` Just 7
            Map.lookup testPeer seen `shouldBe` Just number
            storedSeen appended `shouldBe` seen

    describe "9.13.1 状態キャッシュを使ってよいのは、この端末の鍵で認証でき、末端の TxDigest が一致するときだけ" $ do
        it "starts from a cache that matches (so the checks below are not vacuous)" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            book <- bookIdOf stored
            key <- deviceCacheKey book
            marked <- coveringCache root stored
            -- 正しい鍵・末端・証明なら、置いた状態をそのまま起点にする（目印として空の状態を置く）
            writeStateCache key root marked {cacheState = emptyBookState}
            storedState <$> loaded root `shouldReturn` emptyBookState
        it
            "ignores a cache sealed with the shared data key (another device holding the key cannot forge it)"
            \root -> do
                h <- closingHistory
                saveAll root (recordedTxs h)
                stored <- loaded root
                book@(Id repo) <- bookIdOf stored
                dek <-
                    readKey testKeys repo testPeer (DataKey 1) >>= either (fail . show) (expectJust "the data key")
                forged <- coveringCache root stored
                writeStateCache dek root forged {cacheState = emptyBookState}
                storedState <$> loaded root `shouldReturn` historyState h
                key <- deviceCacheKey book
                fmap cacheState <$> readStateCache key root `shouldReturn` Just (historyState h)
        it "ignores a cache whose tip digest does not match the stored bytes, and rewrites it" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            book <- bookIdOf stored
            key <- deviceCacheKey book
            good <- coveringCache root stored
            writeStateCache
                key
                root
                good {cacheState = emptyBookState, cacheTips = Set.singleton (sha256 "another content")}
            storedState <$> loaded root `shouldReturn` historyState h
            digest <- tipDigest stored
            fmap (\c -> (cacheTips c, cacheState c)) <$> readStateCache key root
                `shouldReturn` Just (Set.singleton digest, historyState h)
        it "verifies an object whose attestation does not match its file, and replaces the attestation" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            book <- bookIdOf stored
            key <- deviceCacheKey book
            good <- coveringCache root stored
            let
                wrong = Map.map (const (Attestation (sha256 "other bytes"))) (cacheObjects good)
            writeStateCache key root good {cacheObjects = wrong}
            again <- loaded root
            storedTxs again `shouldBe` storedTxs stored
            fmap cacheObjects <$> readStateCache key root `shouldReturn` Just (cacheObjects good)
            storedState <$> loaded root `shouldReturn` historyState h
            fullState root `shouldReturn` historyState h

    describe "9.13.1 owl check は全件を再生し、キャッシュから続けた再生と比べる" $ do
        it "reports a cache whose state differs from a full replay, and rewrites it from the records" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            book <- bookIdOf stored
            key <- deviceCacheKey book
            good <- coveringCache root stored
            writeStateCache key root good {cacheState = emptyBookState}
            checked <- loadBookFull testKeys root testPeer >>= either (fail . show) pure
            reportCacheDiffers (storedReport checked) `shouldBe` True
            storedState checked `shouldBe` historyState h
            fmap cacheState <$> readStateCache key root `shouldReturn` Just (historyState h)
        it "does not report a cache that matches the full replay" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            book <- bookIdOf stored
            key <- deviceCacheKey book
            readStateCache key root >>= (`shouldSatisfy` (== Just (storedState stored)) . fmap cacheState)
            checked <- loadBookFull testKeys root testPeer >>= either (fail . show) pure
            reportCacheDiffers (storedReport checked) `shouldBe` False
            reportCacheDiffers (storedReport stored) `shouldBe` False
