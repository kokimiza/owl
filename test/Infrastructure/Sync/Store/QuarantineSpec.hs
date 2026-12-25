-- | Quarantine と検証（設計書 9.11.6）のテスト。
module Infrastructure.Sync.Store.QuarantineSpec (spec) where

import Data.Bits (xor)
import Data.Foldable (for_)
import Data.List (uncons)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Domain.Book hiding (createBook)
import Domain.Shared.Epoch (Epoch (..))
import Domain.Shared.Id (Id (..), Kind (KTx))
import Infrastructure.Codec (encodeTxBody)
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest (Manifest (..), loadManifest)
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.Tx (LoadReport (..), StoredBook (..), StoredTx (..))
import Infrastructure.Sync.Store
import Infrastructure.Sync.Store.Fixture
import Infrastructure.Sync.Store.Quarantine (storeQuarantined)
import Support.Fixtures (expectJust, lastOf, mkId)
import Support.History (History (..), closingHistory)
import Support.Store (otherPeer, sealObject, testKeys, testPeer)
import Support.TempDir (copyDirectory, withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "AC-087 Quarantine と検証" do
        it "keeps an object whose ciphertext does not authenticate as undecryptable, not as malformed" \root ->
            withTempDir \other -> do
                h <- closingHistory
                saveAll root (recordedTxs h)
                saveAll other (take 1 (recordedTxs h))
                have <- syncInventory other
                missing <- filter (`notElem` have) <$> syncInventory root
                (objectId, _) <- expectJust "a missing object" (uncons missing)
                bytes <- syncObjectBytes root objectId >>= expectJust "its bytes"
                -- 見出しは正しいまま、認証タグの最後のバイトだけを変える
                (sealed, tag) <- expectJust "the last byte" (BS.unsnoc bytes)
                _ <-
                    receiveObject testKeys other testPeer otherPeer objectId (BS.snoc sealed (tag `xor` 1))
                        >>= either (fail . show) pure
                map quarantinedReason <$> listQuarantine other `shouldReturn` [Just Undecryptable]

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
            (header, _) <- lastOf "the saved Txs" txs
            let
                digestOf t = stxDigest <$> Map.lookup t (storedTxs stored)
            Id objectId <- generateId
            -- 同じ Tx ID でイベントを取り除いた、署名の通る別内容
            body <- either (fail . show) pure (encodeTxBody digestOf otherPeer (Epoch 1) header [])
            bytes <- sealObject testKeys otherPeer objectId (txBook header) "Tx" body
            receiveObject testKeys root testPeer otherPeer objectId (LBS.toStrict bytes)
                >>= either (fail . show) (const (pure ()))
            items <- listQuarantine root
            map quarantinedReason items `shouldBe` [Just EquivocationReason]
            discardQuarantine root objectId False `shouldReturn` False
            discardQuarantine root objectId True `shouldReturn` True

        it "9.11.6 reads back every reason an object is held for" \root -> do
            let
                reasons = [minBound .. maxBound] :: [QuarantineReason]
            for_ (zip [1 ..] reasons) \(n, reason) -> do
                let
                    Id objectId = mkId n :: Id 'KTx
                storeQuarantined root otherPeer objectId "held" (Just reason)
            map quarantinedReason <$> listQuarantine root `shouldReturn` map Just reasons

        it "does not store oversized objects" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            Id objectId <- generateId
            receiveObject testKeys root testPeer otherPeer objectId (BS.replicate (17 * 1024 * 1024) 0)
                `shouldReturn` Right (Promotion 0 0 1)
            listQuarantine root `shouldReturn` []

        it "9.5.3 finishes a promotion that stopped after the object and before the manifest" \root -> withTempDir \source -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            tip <- lastOf "the saved Txs" txs
            saveAll root txs
            copyDirectory root source
            mine <- forkFact 402 "端末Aの記録" (historyState h)
            theirs <- forkFact 403 "端末Bの記録" (historyState h)
            append root [txId (fst tip)] (recorded mine)
            append source [txId (fst tip)] (recorded theirs)
            branch <-
                Map.lookup (txId (committedTx theirs)) . storedTxs <$> loaded source >>= expectJust "their Tx"
            bytes <- syncObjectBytes source (stxObject branch) >>= expectJust "their object"
            withTempDir \stopped -> do
                copyDirectory root stopped
                _ <- receiveObject testKeys root testPeer otherPeer (stxObject branch) bytes
                whole <- loaded root
                Map.member (txId (committedTx theirs)) (storedTxs whole) `shouldBe` True
                -- 正本へ書いた後、Manifest の前に止まった：オブジェクトも Quarantine も残っている
                for_
                    [ objectPath stopped (stxObject branch)
                    , quarantineDir stopped </> (UUID.toString (stxObject branch) <> ".owl")
                    ]
                    \file -> do
                        createDirectoryIfMissing True (takeDirectory file)
                        BS.writeFile file bytes
                partial <- loaded stopped
                reportUnreachable (storedReport partial) `shouldBe` [txId (committedTx theirs)]
                -- 次の同期の巡で続きを行う（新しい受信がなくても）
                _ <- mergeInTurn testKeys stopped testPeer 0
                finished <- loaded stopped
                (canonicalOf finished == canonicalOf whole) `shouldBe` True
                reportUnreachable (storedReport finished) `shouldBe` []
                listQuarantine stopped `shouldReturn` []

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
                        loadManifest testKeys root book testPeer testPeer >>= \case
                            Right (Just (m, _)) -> pure m
                            other -> fail ("manifest: " <> show other)
                    manifestSeq manifest `shouldBe` 2
                _ -> expectationFailure "history too short"
