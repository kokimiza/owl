-- | 同期の Quarantine・昇格・統合・競合解決（設計書 9.11、AC-085〜AC-088）。
module Infrastructure.Sync.StoreSpec (spec) where

import Control.Monad (forM_, void)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Chart.AddAccount (addAccount)
import Application.Command.Env (Committed (..))
import Application.Command.Fact.RecordFact (recordFact)
import Application.Port.Chart.AddAccount
import Application.Port.Fact.RecordFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book
import Domain.Event (DomainEvent)
import Domain.Fact (InitialFactStatus (..))
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (sha256)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (canonicalJson, encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest, saveManifest)
import Infrastructure.Store.Object (encodeObject, objectPath)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), loadBook, storedTips)
import Infrastructure.Sync.Store
import Support.AppFixtures (purchaseContent)
import Support.Fixtures (mkId)
import Support.History (History (..), closingHistory, historyEnv)
import Support.Store (otherPeer, registerTestKeys, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.Store.Tx qualified as Tx


type Saved = (TxHeader, [DomainEvent])


recordedTxs :: History -> [Saved]
recordedTxs = map (fmap toList) . historyTxs


recorded :: Committed r -> Saved
recorded c = (committedTx c, toList (committedEvents c))


append :: FilePath -> [Id 'KTx] -> Saved -> IO ()
append root tips (h, es) = do
    case txLink h of
        Genesis -> registerTestKeys (txBook h)
        _ -> pure ()
    Tx.appendTx testKeys root testPeer tips h es >>= either (fail . show) (const (pure ()))


saveAll :: FilePath -> [Saved] -> IO ()
saveAll root txs =
    forM_ (zip ([] : map (pure . txId . fst) txs) txs) (uncurry (append root))


loaded :: FilePath -> IO StoredBook
loaded root = loadBook testKeys root testPeer >>= either (fail . show) pure


forkFact :: Word64 -> Text -> BookState -> IO (Committed RecordFactResponse)
forkFact seed description s =
    either
        (fail . show)
        pure
        ( recordFact
            (historyEnv seed)
            s
            (RecordFactRequest Nothing purchaseContent {fcDescription = description} AsConfirmed "手入力")
        )


forkAccount :: Word64 -> Text -> BookState -> IO (Committed AddAccountResponse)
forkAccount seed code s =
    either
        (fail . show)
        pure
        (addAccount (historyEnv seed) s (AddAccountRequest code "分岐で追加" "51" True False False False))


-- | 他の端末が作った Tx を保存オブジェクトとして直接置き、Manifest の末端に加える。
placeBranch :: FilePath -> Saved -> IO ()
placeBranch root (h, es) = do
    registerTestKeys (txBook h)
    stored <- loaded root
    let
        digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
    Id objectId <- generateId
    body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) h es)
    createDirectoryIfMissing True (takeDirectory (objectPath root objectId))
    bytes <- encodeObject testKeys otherPeer objectId (txBook h) "Tx" body >>= either fail pure
    LBS.writeFile (objectPath root objectId) bytes
    let
        digest = sha256 (LBS.toStrict (canonicalJson body))
    case storedManifest stored of
        Just (m, _) -> do
            Id o <- generateId
            void $
                saveManifest
                    testKeys
                    root
                    (txBook h)
                    o
                    m {
                        manifestTips = Map.insert (txId h) digest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
        Nothing -> fail "no manifest"


divergedFacts :: FilePath -> IO (Id 'KTx, Id 'KTx)
divergedFacts root = do
    h <- closingHistory
    let
        txs = recordedTxs h
    saveAll root txs
    a <- forkFact 400 "端末Aの記録" (historyState h)
    append root [txId (fst (last txs))] (recorded a)
    b <- forkFact 401 "端末Bの記録" (historyState h)
    placeBranch root (recorded b)
    pure (txId (committedTx a), txId (committedTx b))


spec :: Spec
spec = around withTempDir do
    describe "AC-088 Anti-Entropy の欠落補完" do
        it "promotes missing objects received out of order and drops duplicates" \root ->
            withTempDir \other -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                saveAll root txs
                saveAll other (take 1 txs)
                inventory <- syncInventory root
                have <- syncInventory other
                let
                    missing = [i | i <- inventory, i `notElem` have]
                missing `shouldSatisfy` (not . null)
                forM_ (reverse missing) \objectId -> do
                    bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                    receiveObject testKeys other testPeer otherPeer objectId bytes
                        >>= either (fail . show) (const (pure ()))
                listQuarantine other `shouldReturn` []
                tipsOther <- storedTips <$> loaded other
                tipsRoot <- storedTips <$> loaded root
                tipsOther `shouldBe` tipsRoot
                -- 同じオブジェクトをもう一度受け取っても重複しない
                case missing of
                    objectId : _ -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys other testPeer otherPeer objectId bytes
                            `shouldReturn` Right (Promotion 0 0 0 Nothing)
                        listQuarantine other `shouldReturn` []
                    [] -> expectationFailure "no missing objects"

    describe "AC-087 Quarantine と検証" do
        it "keeps malformed data out of the canonical store until discarded" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            countBefore <- Map.size . storedTxs <$> loaded root
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId "not an envelope"
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedObject items `shouldBe` [objectId]
            map quarantinedReason items `shouldSatisfy` all (/= Nothing)
            Map.size . storedTxs <$> loaded root `shouldReturn` countBefore
            discardQuarantine root objectId False `shouldReturn` True
            listQuarantine root `shouldReturn` []

        it "rejects an equivocating transaction and keeps the evidence unless forced" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            stored <- loaded root
            let
                (header, _) = last txs
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            -- 同じ Tx ID でイベントを取り除いた、署名の通る別内容
            body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) header [])
            bytes <- encodeObject testKeys otherPeer objectId (txBook header) "Tx" body >>= either fail pure
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just EquivocationReason]
            discardQuarantine root objectId False `shouldReturn` False
            discardQuarantine root objectId True `shouldReturn` True

        it "does not store oversized objects" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId (BS.replicate (17 * 1024 * 1024) 0)
                `shouldReturn` Right (Promotion 0 0 1 Nothing)
            listQuarantine root `shouldReturn` []

        it "rejects a rolled-back manifest" \root -> do
            h <- closingHistory
            case recordedTxs h of
                first' : second : _ -> do
                    saveAll root [first']
                    old <- ownManifestBytes testKeys root testPeer >>= maybe (fail "no manifest") pure
                    append root [txId (fst first')] second
                    receiveManifest testKeys root testPeer testPeer (snd old) `shouldReturn` Right False
                    book <- maybe (fail "no book") pure . storedBookId =<< loaded root
                    manifest <-
                        loadManifest testKeys root book testPeer >>= \case
                            Right (Just (m, _)) -> pure m
                            other -> fail ("manifest: " <> show other)
                    manifestSeq manifest `shouldBe` 2
                _ -> expectationFailure "history too short"

    describe "AC-085 決定論的統合 Tx と Attestation" do
        it "merges diverged branches and records this terminal's attestation" \root -> do
            _ <- divergedFacts root
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))
            mergeIfPossible testKeys root testPeer `shouldReturn` Right Nothing
            tips <- storedTips <$> loaded root
            length tips `shouldBe` 1
            case tips of
                [mergeTx] -> attestationFor testKeys root testPeer mergeTx `shouldReturn` [testPeer]
                _ -> expectationFailure "not merged"

        it "rejects a forged merge transaction that is not the deterministic merge" \root -> do
            (a, b) <- divergedFacts root
            stored <- loaded root
            let
                book = maybe (Id UUID.nil) id (storedBookId stored)
                forged =
                    TxHeader {
                        txBook = book
                        , txId = mkId 9200
                        , txLink = Merges (a :| [b]) [b]
                        , txActor = System "owl-merge/1"
                        , txRecordedAt = UTCTime (fromGregorian 1970 1 1) 0
                        }
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            body <- either (fail . show) pure (encodeTxBody digestOf UUID.nil (Epoch 1) forged [])
            bytes <- encodeObject testKeys testPeer objectId book "Tx" body >>= either fail pure
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just DagViolation]
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))

    describe "AC-086 競合の確認と解決 Tx" do
        it "reports the conflict and resolves it without deleting the excluded branch" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            a <- forkAccount 410 "5196" (historyState h)
            append root [txId (fst (last txs))] (recorded a)
            b <- forkAccount 411 "5195" (historyState h)
            placeBranch root (recorded b)
            conflicts <- syncConflicts testKeys root testPeer >>= either (fail . show) pure
            conflicts `shouldSatisfy` maybe False (const True)
            resolveConflict testKeys root testPeer (User "owner") (txId (committedTx a)) "科目表の変更を残す"
                `shouldReturn` Right (Right ())
            stored <- loaded root
            length (storedTips stored) `shouldBe` 1
            -- 除外した系列の Tx は正本に残る
            Map.member (txId (committedTx b)) (storedTxs stored) `shouldBe` True
            syncConflicts testKeys root testPeer `shouldReturn` Right Nothing
