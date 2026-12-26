{- | 正本を一時点の状態として読み、その様子と末端で追記の判断を省く（設計書 9.5.1・9.6.1）と、
検証の証明を使ってよい条件（9.13.1）。
-}
module Infrastructure.Store.SnapshotSpec (spec) where

import Control.Monad (void, when)
import Data.ByteArray (ScrubbedBytes)
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import Test.Hspec

import Data.ByteArray qualified as BA
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map

import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Shared.Digest (TxDigest, sha256)
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec.Redactable (newSaltSeed, sealBody)
import Infrastructure.Crypto.KeyStore (KeySlot (..), KeyStore (..), readKey)
import Infrastructure.Store.Attestation (Attestation (..))
import Infrastructure.Store.AttestationCache
import Infrastructure.Store.Manifest (loadSeen, manifestAnnouncement, saveSeen)
import Infrastructure.Store.Object (decodeObject, encodeObject, objectPath)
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


-- | この端末だけが持つ、証明のキャッシュの鍵（自端末の署名鍵から導く）。
deviceCacheKey :: BookId -> IO ScrubbedBytes
deviceCacheKey book@(Id repo) =
    readKey testKeys repo testPeer SigningKey >>= \case
        Right (Just seed) -> pure (attestationCacheKey seed book)
        other -> fail ("no signing key: " <> show other)


-- | 正本のすべてのオブジェクトの、今のファイルのハッシュを置いた証明。
coveringAttestations :: FilePath -> StoredBook -> IO (Map.Map UUID Attestation)
coveringAttestations root stored =
    Map.fromList
        <$> traverse
            (\t -> (stxObject t,) . Attestation . sha256 <$> BS.readFile (objectPath root (stxObject t)))
            (Map.elems (storedTxs stored))


bookIdOf :: StoredBook -> IO BookId
bookIdOf = expectJust "the book id" . storedBookId


fullState :: FilePath -> IO BookState
fullState root = storedState <$> (loadBookFull testKeys root testPeer >>= either (fail . show) pure)


-- | 最後の Tx のファイルだけを、登録されていない鍵で署名し直したものに差し替えた帳簿。
data Forged = Forged {
    forgedBook :: StoredBook
    , forgedFile :: FilePath
    , repositoryOf :: UUID
    }


resignedByImpostor :: FilePath -> History -> IO Forged
resignedByImpostor root h = do
    ((final, events), tip) <- savedButLast root h
    known <- loaded root
    seed <- newSaltSeed
    (stored, _, _) <-
        appendKnown testKeys seed root testPeer known [tip] final events [] >>= either (fail . show) pure
    book@(Id repository) <- bookIdOf stored
    target <- expectJust "the last transaction" (Map.lookup (txId final) (storedTxs stored))
    let
        file = objectPath root (stxObject target)
        impostor =
            testKeys {
                fetchSecret = \name ->
                    if "/sign" `isSuffixOf` name
                        then pure (Right (Just (BA.convert (BS.replicate 32 9))))
                        else fetchSecret testKeys name
                }
    (kind, body) <-
        BS.readFile file
            >>= decodeObject testKeys testPeer book (Just (stxObject target))
            >>= either (fail . show) pure
    -- 同じソルトなので、内容（TxDigest）は変わらず、署名だけが違う
    resigned <-
        encodeObject impostor testPeer (stxObject target) book kind (sealBody seed body)
            >>= either fail pure
    BS.writeFile file (LBS.toStrict resigned)
    pure (Forged stored file repository)


-- | このファイルを読めないとして拒否した。
rejects :: FilePath -> Either StoreError a -> Bool
rejects file = \case
    Left (Unreadable path _) -> path == file
    _ -> False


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

    describe "9.13.1 検証の証明を使ってよいのは、この端末の鍵で認証でき、ファイルのハッシュが一致するときだけ" $ do
        it
            "NFR-SEC-016 ignores attestations sealed with the shared data key (another device holding the key cannot forge them)"
            \root -> do
                h <- closingHistory
                forged <- resignedByImpostor root h
                dek <-
                    readKey testKeys (repositoryOf forged) testPeer (DataKey 1)
                        >>= either (fail . show) (expectJust "the data key")
                coveringAttestations root (forgedBook forged) >>= saveAttestations dek root
                void <$> loadBook testKeys root testPeer >>= (`shouldSatisfy` rejects (forgedFile forged))
        it "verifies an object whose attestation does not match its file, and replaces the attestation" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            key <- bookIdOf stored >>= deviceCacheKey
            good <- coveringAttestations root stored
            Map.size good `shouldBe` Map.size (storedTxs stored)
            saveAttestations key root (Attestation (sha256 "other bytes") <$ good)
            again <- loaded root
            storedTxs again `shouldBe` storedTxs stored
            storedState again `shouldBe` historyState h
            loadAttestations key root `shouldReturn` good

    describe "9.13.1 12.4 owl check は検証の証明を使わず、全件の署名を検証する" $ do
        it "NFR-SEC-016 rejects a signature that opening the book trusts through its attestation" \root -> do
            h <- closingHistory
            forged <- resignedByImpostor root h
            -- 証明がなければ拒否する
            void <$> loadBook testKeys root testPeer >>= (`shouldSatisfy` rejects (forgedFile forged))
            -- この端末の証明があれば、開くときは署名を確かめ直さない。検査では確かめ直す
            key <- deviceCacheKey (Id (repositoryOf forged))
            coveringAttestations root (forgedBook forged) >>= saveAttestations key root
            storedState <$> loaded root `shouldReturn` historyState h
            void <$> loadBookFull testKeys root testPeer >>= (`shouldSatisfy` rejects (forgedFile forged))
        it "replaces the attestations with those it verified itself" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            key <- bookIdOf stored >>= deviceCacheKey
            good <- coveringAttestations root stored
            saveAttestations key root (Attestation (sha256 "other bytes") <$ good)
            _ <- loadBookFull testKeys root testPeer >>= either (fail . show) pure
            loadAttestations key root `shouldReturn` good
