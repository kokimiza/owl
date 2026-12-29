-- | 決定論的な統合 Tx と競合の解決（設計書 9.11.7）のテスト。
module Infrastructure.Sync.Store.MergeSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory
    ( doesFileExist
    , listDirectory
    )
import System.FilePath (dropExtension)
import Test.Hspec

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Domain.Book hiding (createBook)
import Domain.Shared.Actor (Actor (..), declaredUser)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..))
import Infrastructure.Codec (encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.AttestationCache (attestationCachePath)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), storedTips)
import Infrastructure.Sync.Store
import Infrastructure.Sync.Store.Fixture
import Infrastructure.Sync.Store.Quarantine
    ( attestationPath
    , storeQuarantined
    )
import Support.Fixtures
    ( expectJust
    , lastOf
    , mkId
    )
import Support.History (History (..), closingHistory)
import Support.Store (otherPeer, sealObject, testKeys, testPeer)
import Support.TempDir (withTempDir)

import Infrastructure.Store.Tx qualified as Tx


spec :: Spec
spec = parallel $ around withTempDir do
    describe "AC-085 決定論的統合 Tx と Attestation" do
        it "merges diverged branches and records this terminal's attestation" \root -> do
            _ <- divergedFacts root
            storedTips <$> loaded root >>= (`shouldSatisfy` ((== 2) . length))
            mergeIfPossible testKeys root testPeer `shouldReturn` Right (Nothing, [])
            tips <- storedTips <$> loaded root
            length tips `shouldBe` 1
            case tips of
                [mergeTx] -> attestationFor testKeys root testPeer mergeTx `shouldReturn` [testPeer]
                _ -> expectationFailure "not merged"

        it
            "9.5.3 accepts an attestation it already holds, as after stopping before the quarantine was cleared"
            \root -> do
                _ <- divergedFacts root
                mergeIfPossible testKeys root testPeer `shouldReturn` Right (Nothing, [])
                held <- listDirectory (attestationsDir root)
                objectId <- expectJust "the attestation" (UUID.fromString . dropExtension =<< listToMaybe held)
                bytes <- readStrict (attestationPath root objectId)
                storeQuarantined root otherPeer objectId bytes Nothing
                promoteQuarantine testKeys root testPeer >>= either (fail . show) (const (pure ()))
                listQuarantine root `shouldReturn` []
                readStrict (attestationPath root objectId) `shouldReturn` bytes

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
            bytes <- sealObject testKeys testPeer objectId book "Tx" body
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
            tip <- lastOf "the saved Txs" txs
            append root [txId (fst tip)] (recorded a)
            b <- forkAccount 411 "5195" (historyState h)
            placeBranch root (recorded b)
            conflicts <- syncConflicts testKeys root testPeer >>= either (fail . show) pure
            conflicts `shouldSatisfy` maybe False (const True)
            resolveConflict
                testKeys
                root
                testPeer
                (declaredUser "owner")
                Nothing
                (txId (committedTx a))
                "科目表の変更を残す"
                `shouldReturn` Right []
            stored <- loaded root
            length (storedTips stored) `shouldBe` 1
            -- 除外した系列の Tx は正本に残る
            Map.member (txId (committedTx b)) (storedTxs stored) `shouldBe` True
            syncConflicts testKeys root testPeer `shouldReturn` Right Nothing
        it
            "13.18 P-14 opening with attestations from before a resolution gives the same book as a full replay"
            \_ ->
                for_ [True, False] \keepsFirst -> withTempDir \inner -> do
                    h <- closingHistory
                    let
                        txs = recordedTxs h
                    saveAll inner txs
                    a <- forkAccount 410 "5196" (historyState h)
                    tip <- lastOf "the saved Txs" txs
                    append inner [txId (fst tip)] (recorded a)
                    b <- forkAccount 411 "5195" (historyState h)
                    placeBranch inner (recorded b)
                    -- 二つの系列の証明が、解決の前にキャッシュに書かれている
                    diverged <- loaded inner
                    doesFileExist (attestationCachePath inner) `shouldReturn` True
                    let
                        (kept, dropped) = if keepsFirst then (a, b) else (b, a)
                    resolveConflict
                        testKeys
                        inner
                        testPeer
                        (declaredUser "owner")
                        Nothing
                        (txId (committedTx kept))
                        "残す系列を選んだ"
                        `shouldReturn` Right []
                    cached <- loaded inner
                    full <- Tx.loadBookFull testKeys inner testPeer >>= either (fail . show) pure
                    storedState cached `shouldBe` storedState full
                    bookChart (storedState cached) `shouldBe` bookChart (committedState kept)
                    bookChart (storedState cached) `shouldNotBe` bookChart (committedState dropped)
                    bookChart (storedState diverged) `shouldNotBe` bookChart (storedState cached)
