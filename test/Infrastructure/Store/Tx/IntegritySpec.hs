-- | 欠落・差し替えの検出と、読めないファイル（設計書 9.4.2・9.6）のテスト。
module Infrastructure.Store.Tx.IntegritySpec (spec) where

import Control.Exception (IOException, try)
import Data.Either (isRight)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Traversable (for)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Domain.Book
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Crypto.KeyStore
    ( KeySlot (..)
    , KeyStore (..)
    , KeyStoreError (..)
    , readKey
    , writeKey
    )
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx hiding (appendTx)
import Infrastructure.Store.Tx.Fixture
import Support.Fixtures (expectRight)
import Support.History
import Support.Store (memoryKeyStore, otherPeer, testKeys, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "TS5 9.4.2 CHK-INT-04 FR-VER-006 欠落・差し替えの検出" $ do
        it "a missing tip is an integrity error: the book can be viewed but not changed" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            case reverse txs of
                (lastTx, _) : _ -> do
                    removeFile =<< objectOf root (txId lastTx)
                    stored <- loaded root
                    problemsOf stored `shouldSatisfy` elem (TipMissing (txId lastTx))
                    next <- fork 311 "5182" (historyState h)
                    appendTx root testPeer (storedTips stored) (committedTx next) (snd (recorded next))
                        `returnsSatisfying` \case
                            Left (Unhealthy ps) -> TipMissing (txId lastTx) `elem` ps
                            _ -> False
                [] -> expectationFailure "empty history"
        it "a transaction removed from the middle is refused (a missing parent)" \root -> do
            h <- closingHistory
            case recordedTxs h of
                txs@(_ : (removed, _) : (orphan, _) : _) -> do
                    saveAll root txs
                    removeFile =<< objectOf root (txId removed)
                    loadBook testKeys root testPeer `returnsSatisfying` \case
                        Left (StoreLineage es) -> MissingParent (txId orphan) (txId removed) `elem` es
                        _ -> False
                _ -> expectationFailure "history too short"
        it
            "a transaction replaced by other content is detected by the TxDigest of its child or the manifest"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                digests <- digestsIn root
                case txs of
                    _ : (replaced, es) : (child, _) : _ -> do
                        removeFile =<< objectOf root (txId replaced)
                        -- 同じ Tx ID で、別の主体が記録したことにした内容
                        -- 同じ Tx ID で、別の端末が作ったことにした内容
                        _ <- placeRaw root otherPeer digests (replaced, es)
                        stored <- loaded root
                        problemsOf stored `shouldSatisfy` elem (ParentDigestMismatch (txId child) (txId replaced))
                    _ -> expectationFailure "history too short"
                case reverse txs of
                    (lastTx, es) : _ -> withTempDir \other -> do
                        saveAll other txs
                        removeFile =<< objectOf other (txId lastTx)
                        otherDigests <- digestsIn other
                        _ <- placeRaw other otherPeer otherDigests (lastTx, es)
                        stored <- loadBook testKeys other testPeer >>= either (fail . show) pure
                        problemsOf stored `shouldSatisfy` elem (TipDigestMismatch (txId lastTx))
                    [] -> expectationFailure "empty history"
        it "a manifest whose count does not match is an integrity error" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            book <- bookOf txs
            m <- manifestOf root book
            Id o <- generateId
            _ <- saveManifest testKeys root book o m {manifestTxCount = manifestTxCount m + 1}
            problemsOf <$> loaded root `shouldReturn` [CountMismatch (length txs + 1) (length txs)]
        it
            "9.10.3 refuses to sign a manifest at an epoch this device cannot verify, keeping the book readable"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                book@(Id repository) <- bookOf txs
                m <- manifestOf root book
                -- 参加したばかりの端末に当たる鍵の置き場：自分の公開鍵の登録（ピン）が Epoch 2 からしかない。
                -- 複製が追いつく前の Epoch 1 で署名すると、この端末自身が読めなくなる
                joined <- memoryKeyStore
                let
                    copied from to = do
                        key <-
                            readKey testKeys repository testPeer from >>= either (fail . show) (maybe (fail (show from)) pure)
                        writeKey joined repository testPeer to key >>= either (fail . show) pure
                copied (DataKey 1) (DataKey 1)
                copied SigningKey SigningKey
                copied (TrustedSigner testPeer 1) (TrustedSigner testPeer 2)
                Id o <- generateId
                written <- try @IOException (saveManifest joined root book o m {manifestEpoch = Epoch 1})
                either (const True) (const False) written `shouldBe` True
                manifestOf root book `shouldReturn` m
        it "9.6 a transaction copied in from elsewhere is not adopted (not reachable from the manifest)" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            -- 最初の Tx から分岐した、他の端末の Tx
            stranger <- fork 312 "5197" (historyState h)
            case txs of
                (g, _) : _ -> do
                    _ <-
                        placeRaw
                            root
                            otherPeer
                            digests
                            ((committedTx stranger) {txLink = Follows (txId g)}, snd (recorded stranger))
                    stored <- loaded root
                    reportUnreachable (storedReport stored) `shouldBe` [txId (committedTx stranger)]
                    storedState stored `shouldBe` historyState h
                    problemsOf stored `shouldBe` []
                [] -> expectationFailure "empty history"
        it
            "FR-SYN-007 warns that a rollback cannot be detected when the record of seen manifests is unreadable"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                reportSeenLost . storedReport <$> loaded root `shouldReturn` False
                BS.writeFile (seenFile root) "not = [toml"
                stored <- loaded root
                reportSeenLost (storedReport stored) `shouldBe` True
                reportRollback (storedReport stored) `shouldBe` Nothing
                problemsOf stored `shouldBe` []
        it "FR-SYN-007 treats a record naming something other than a device as unreadable" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            BS.writeFile (seenFile root) "\"not-a-device\" = 3\n"
            reportSeenLost . storedReport <$> loaded root `shouldReturn` True
        it
            "FR-SYN-007 warns when the device's manifest is older than one seen before, and keeps numbering upwards"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                book <- bookOf txs
                saveSeen root (Map.fromList [(testPeer, 100)])
                stored <- loaded root
                reportRollback (storedReport stored) `shouldBe` Just (OlderThanSeen (fromIntegral (length txs)) 100)
                next <- fork 313 "5196" (historyState h)
                appendTx root testPeer (tipOf txs) (committedTx next) (snd (recorded next))
                    `returnsSatisfying` either (const False) (const True)
                manifestSeq <$> manifestOf root book `shouldReturn` 101

    describe "TS6 9.2 9.7 読めないファイルは黙って読み飛ばさない" $ do
        let
            withStored check = \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                case txs of
                    _ : (second, _) : _ -> objectOf root (txId second) >>= check root
                    _ -> expectationFailure "history too short"
            unreadable path = \case
                Left (Unreadable p _) -> p == path
                _ -> False
        it "rejects a corrupt object and names it" $ withStored \root path -> do
            BS.writeFile path "OWLOBJ\n{\"format\":1"
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "E-CRY-001 a key store that fails once is not reported as damage to the book" $ withStored \root _ -> do
            -- 何度目の読取りが失敗しても、ファイルの差し替えとは言わない（読めるようになれば同じ帳簿が開く）
            asked <- newIORef (0 :: Int)
            let
                counting =
                    testKeys {
                        fetchSecret = \name -> atomicModifyIORef' asked (\n -> (n + 1, ())) *> fetchSecret testKeys name
                        }
            _ <- expectRight "the book" =<< loadBookFull counting root testPeer
            total <- readIORef asked
            outcomes <- for [1 .. total] \nth -> do
                turn <- newIORef (0 :: Int)
                let
                    failing =
                        testKeys {
                            fetchSecret = \name -> do
                                n <- atomicModifyIORef' turn (\n -> (n + 1, n + 1))
                                if n == nth then pure (Left KeyStoreUnavailable) else fetchSecret testKeys name
                            }
                loadBookFull failing root testPeer
            [e | Left e <- outcomes] `shouldSatisfy` (not . null)
            [e | Left e <- outcomes, e /= StoreFailed KeyStoreUnavailableReason] `shouldBe` []
            loadBookFull testKeys root testPeer `returnsSatisfying` isRight
        it "E-CRY-002 a key that this device does not hold is not reported as damage to the book" $ withStored \root _ -> do
            empty <- memoryKeyStore
            loadBook empty root testPeer
                `returnsSatisfying` \case
                    Left (KeyAbsent _) -> True
                    _ -> False
        it "rejects an object of another book (the envelope names another repository)" $ withStored \root path -> do
            bytes <- BS.readFile path
            Id book <- either (fail . show) (maybe (fail "no book") pure) =<< loadIdentity root
            Id other <- generateId
            BS.writeFile path (replaceOnce (BC.pack (UUID.toString book)) (BC.pack (UUID.toString other)) bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "rejects an object whose file name is not its id (a swapped object)" $ withStored \root path -> do
            Id other <- generateId
            bytes <- BS.readFile path
            createDirectoryIfMissing True (takeDirectory (objectPath root other))
            BS.writeFile (objectPath root other) bytes
            removeFile path
            loadBook testKeys root testPeer `returnsSatisfying` unreadable (objectPath root other)
        it "9.2.3 rejects an Envelope header that is not in canonical form" $ withStored \root path -> do
            bytes <- BS.readFile path
            BS.writeFile path (replaceOnce "{\"aead\":" "{ \"aead\":" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
        it "CR5 DR-043 rejects an unknown cipher and a newer envelope format" $ withStored \root path -> do
            bytes <- BS.readFile path
            BS.writeFile path (replaceOnce "\"aead\":\"xchacha20poly1305/1\"" "\"aead\":\"rot13/1\"" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
            BS.writeFile path (replaceOnce "\"format\":2" "\"format\":3" bytes)
            loadBook testKeys root testPeer `returnsSatisfying` unreadable path
            BS.writeFile path bytes
            loadBook testKeys root testPeer `returnsSatisfying` either (const False) (const True)
        it "INV-016 rejects a book whose owl.toml is missing, newer or names another book" $ withStored \root _ -> do
            original <- BS.readFile (identityFile root)
            removeFile (identityFile root)
            loadBook testKeys root testPeer `shouldReturn` Left (MissingIdentity root)
            BS.writeFile (identityFile root) (replaceOnce "format = 2" "format = 3" original)
            loadBook testKeys root testPeer `shouldReturn` Left (UnsupportedFormat (identityFile root) 3)
            BS.writeFile (identityFile root) "[book]\nformat = \"two\"\n"
            loadBook testKeys root testPeer `returnsSatisfying` unreadable (identityFile root)
            Id other <- generateId
            BS.writeFile
                (identityFile root)
                ("[book]\nformat = 2\nid = \"" <> BC.pack (UUID.toString other) <> "\"\n")
            loadBook testKeys root testPeer `returnsSatisfying` \case
                Left (Unreadable _ _) -> True
                _ -> False
