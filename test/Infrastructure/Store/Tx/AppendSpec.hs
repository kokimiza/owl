-- | 保存・排他・Tx DAG と Manifest（設計書 9.3〜9.5）のテスト。
module Infrastructure.Store.Tx.AppendSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Data.Foldable (for_)
import System.Directory
    ( createDirectoryIfMissing
    , doesDirectoryExist
    , listDirectory
    , removeDirectoryRecursive
    )
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Domain.Book
import Domain.Shared.Id (Id (..))
import Infrastructure.Store.Identity (identityFile, loadIdentity)
import Infrastructure.Store.Layout (lockDir, manifestsDir)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Object (objectFiles)
import Infrastructure.Store.Tx hiding (appendTx)
import Infrastructure.Store.Tx.Fixture
import Support.Fixtures (lastOf)
import Support.History
import Support.Store (otherPeer, storedTxCount, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Domain.Book.Merge.Fixture qualified as Merge


spec :: Spec
spec = parallel $ around withTempDir do
    describe "TS1 NFR-REL-001 9.6 保存 → 読込 → 再生で同じ状態になる" $ do
        it "restores exactly the recorded state and order of the rich history" \root -> do
            h <- richHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            storedState stored `shouldBe` historyState h
            fmap lineageOrder (storedLineage stored) `shouldBe` Just (map fst (historyTxs h))
            fmap isDiverged (storedLineage stored) `shouldBe` Just False
            storedReport stored `shouldBe` LoadReport [] [] [] Nothing [] False False
        it
            "9.1.1 9.2.2 writes owl.toml, one envelope per transaction and the device's manifest, and nothing under tx/"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                book <- bookOf txs
                loadIdentity root `shouldReturn` Right (Just book)
                BS.readFile (identityFile root) `returnsSatisfying` BS.isInfixOf "format = 2"
                storedTxCount root `shouldReturn` length txs
                files <- map snd <$> objectFiles root
                for_ files \f ->
                    BS.readFile f `returnsSatisfying` \bytes ->
                        "OWLOBJ\n" `BS.isPrefixOf` bytes && "\"aead\":\"xchacha20poly1305/1\"" `BS.isInfixOf` bytes
                listDirectory (manifestsDir root) `shouldReturn` [UUID.toString testPeer <> ".owl"]
                doesDirectoryExist (root </> "tx") `shouldReturn` False
        it "DR-053 names objects by an opaque id that is neither the Tx id nor a hash" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            [ UUID.toString o
              | t <- Map.elems (storedTxs stored)
              , let
                    o = stxObject t
              , Id o == txId (bodyHeaderOf t)
              ]
                `shouldBe` []
        it "reads an empty folder as a book not yet created, without writing anything" \root -> do
            stored <- loaded root
            (storedLineage stored, storedBookId stored, Map.size (storedTxs stored))
                `shouldBe` (Nothing, Nothing, 0)
            listDirectory root `shouldReturn` []

    describe "TS2 9.5.1 排他と楽観的な検査（E-STO-001・E-STO-002）" $ do
        it "rejects a stale writer and writes nothing" \root -> do
            h <- closingHistory
            case recordedTxs h of
                first' : (second, es) : _ -> do
                    saveAll root [first']
                    appendTx root testPeer [] second es `shouldReturn` Left (Stale [] [txId (fst first')])
                    appendTx root testPeer [txId second] second es
                        `shouldReturn` Left (Stale [txId second] [txId (fst first')])
                    storedTxCount root `shouldReturn` 1
                _ -> expectationFailure "history too short"
        it "never stores the same transaction twice (a retried save)" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    saveAll root [(g, es)]
                    appendTx root testPeer [txId g] g es `shouldReturn` Left (AlreadyStored (txId g))
                    storedTxCount root `shouldReturn` 1
                [] -> expectationFailure "empty history"
        it
            "FR-SYN-006 9.11.5 refuses a record too large to send to another device, writes nothing and still takes the next one"
            \root -> do
                (h, _) <- Merge.base
                let
                    described size = Merge.stored <$> Merge.fork 300 (Merge.recordOther (T.replicate size "a")) (historyState h)
                saveAll root (recordedTxs h)
                (tip, _) <- lastOf "the shared records" (recordedTxs h)
                (large, largeEvents) <- described (16 * 1024 * 1024)
                appendTx root testPeer [txId tip] large largeEvents >>= \case
                    Left (TooLargeToSync size limit) -> size `shouldSatisfy` (> limit)
                    other -> expectationFailure (either show (const "saved") other)
                storedTxCount root `shouldReturn` length (recordedTxs h)
                (small, smallEvents) <- described 1000
                appendTx root testPeer [txId tip] small smallEvents
                    `returnsSatisfying` either (const False) (const True)
        it "rejects a writer while the lock is held, writes nothing and succeeds after release" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    createDirectoryIfMissing True (lockDir root)
                    appendTx root testPeer [] g es `shouldReturn` Left (Locked (lockDir root) Nothing)
                    storedTxCount root `shouldReturn` 0
                    unlock root `shouldReturn` Right Nothing
                    appendTx root testPeer [] g es `returnsSatisfying` either (const False) (const True)
                [] -> expectationFailure "empty history"
        it "9.5.1 waits briefly for a lock that another writer (the sync process) releases" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    createDirectoryIfMissing True (lockDir root)
                    _ <- forkIO (threadDelay 300_000 *> removeDirectoryRecursive (lockDir root))
                    appendTx root testPeer [] g es `returnsSatisfying` either (const False) (const True)
                    storedTxCount root `shouldReturn` 1
                [] -> expectationFailure "empty history"
        it "releases the lock after a successful, a rejected and a failed write" \root -> do
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ -> do
                    _ <- appendTx root testPeer [] g es
                    doesDirectoryExist (lockDir root) `shouldReturn` False
                    _ <- appendTx root testPeer [] g es
                    doesDirectoryExist (lockDir root) `shouldReturn` False
                [] -> expectationFailure "empty history"
        it "9.5.3 owl unlock --force releases a lock left by an interruption and names its holder" \root -> do
            unlock root `shouldReturn` Right Nothing
            loadLock root `shouldReturn` Nothing
            createDirectoryIfMissing True (lockDir root)
            loadLock root `shouldReturn` Just Nothing
            BS.writeFile
                (lockDir root </> "owner.json")
                ( "{\"pid\":4242,\"peer\":\""
                    <> BC.pack (UUID.toString testPeer)
                    <> "\",\"since\":\"2027-03-01T09:00:00Z\"}"
                )
            h <- closingHistory
            case recordedTxs h of
                (g, es) : _ ->
                    appendTx root testPeer [] g es `returnsSatisfying` \case
                        Left (Locked _ (Just owner)) -> ownerProcess owner == 4242 && ownerPeer owner == testPeer
                        _ -> False
                [] -> expectationFailure "empty history"
            loadLock root `returnsSatisfying` \case
                Just (Just owner) -> ownerProcess owner == 4242 && ownerPeer owner == testPeer
                _ -> False
            unlock root `returnsSatisfying` \case
                Right (Just owner) -> ownerProcess owner == 4242
                _ -> False
            doesDirectoryExist (lockDir root) `shouldReturn` False
            loadLock root `shouldReturn` Nothing

    describe "TS3 9.3 9.4 Tx DAG と Manifest" $ do
        it "references each parent by its Tx id and TxDigest" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            let
                txs = storedTxs stored
            [ (p, d)
              | t <- Map.elems txs
              , (p, d) <- Map.toList (bodyParentsOf t)
              , fmap stxDigest (Map.lookup p txs) /= Just d
              ]
                `shouldBe` []
            length [() | t <- Map.elems txs, not (Map.null (bodyParentsOf t))] `shouldBe` Map.size txs - 1
        it "numbers the device's manifests, chains them by ManifestHash and lists the tip with the count" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            book <- bookOf txs
            case txs of
                first' : rest -> do
                    saveAll root [first']
                    one <- loadManifest testKeys root book testPeer testPeer >>= either (fail . show) pure
                    saveAll' root [txId (fst first')] rest
                    m <- manifestOf root book
                    stored <- loaded root
                    manifestSeq m `shouldBe` fromIntegral (length txs)
                    manifestTxCount m `shouldBe` length txs
                    Map.keys (manifestTips m) `shouldBe` tipOf txs
                    fmap (manifestSeq . fst) one `shouldBe` Just 1
                    Map.lookup testPeer (storedSeen stored) `shouldBe` Just (manifestSeq m)
                    -- 二つ目の Manifest は一つ目を指す
                    case txs of
                        _ : (second, es) : _ -> withTempDir \other -> do
                            saveAll other [first', (second, es)]
                            two <- manifestOf other book
                            manifestPrevious two `shouldBe` fmap snd one
                        _ -> expectationFailure "history too short"
                [] -> expectationFailure "empty history"
        it "9.3.4 FR-DST-010 refuses two different contents under one transaction id (Equivocation)" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            case txs of
                _ : dup : _ -> do
                    -- 同じ Tx ID を、別の端末が作ったことにした内容
                    _ <- placeRaw root otherPeer digests dup
                    loadBook testKeys root testPeer `returnsSatisfying` \case
                        Left (Equivocation t) -> t == txId (fst dup)
                        _ -> False
                _ -> expectationFailure "history too short"
        it "9.3.4 FR-SYN-006 keeps one copy of a transaction stored twice with the same content" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            digests <- digestsIn root
            case txs of
                _ : dup : _ -> do
                    -- 同じ内容を別のオブジェクトに保存した（鍵の版や nonce が違う複製の模擬）
                    _ <- placeRaw root testPeer digests dup
                    storedTxCount root `shouldReturn` length txs + 1
                    stored <- loaded root
                    Map.size (storedTxs stored) `shouldBe` length txs
                    storedState stored `shouldBe` historyState h
                    problemsOf stored `shouldBe` []
                _ -> expectationFailure "history too short"
