-- | 中断からの復旧（設計書 9.5.3）のテスト。
module Infrastructure.Store.Tx.RecoverySpec (spec) where

import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Domain.Book
import Domain.Shared.Id (Id (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Layout (lockDir, objectsDir)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Tx hiding (appendTx)
import Infrastructure.Store.Tx.Fixture
import Support.History
import Support.Store (storedTxCount, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "TS4 9.5.3 中断からの復旧（障害の注入）" $ do
        it
            "a transaction saved before its manifest is valid, reported as pending and covered by the next save"
            \root -> do
                h <- closingHistory
                let
                    txs = recordedTxs h
                book <- bookOf txs
                case reverse txs of
                    lastTx : earlierRev -> do
                        let
                            earlier = reverse earlierRev
                        saveAll root earlier
                        previous <- BS.readFile (manifestPath root testPeer)
                        saveAll' root (tipOf earlier) [lastTx]
                        -- 手順 5 の後・6 の前で中断した：Manifest を一つ前に戻す
                        BS.writeFile (manifestPath root testPeer) previous
                        stored <- loaded root
                        reportPending (storedReport stored) `shouldBe` [txId (fst lastTx)]
                        problemsOf stored `shouldBe` []
                        storedState stored `shouldBe` historyState h
                        -- 次の書込で Manifest に含める
                        next <- fork 310 "5181" (historyState h)
                        appendTx root testPeer [txId (fst lastTx)] (committedTx next) (snd (recorded next))
                            `returnsSatisfying` either (const False) (const True)
                        m <- manifestOf root book
                        manifestTxCount m `shouldBe` length txs + 1
                        reportPending . storedReport <$> loaded root `shouldReturn` []
                    [] -> expectationFailure "empty history"
        it "a book whose first manifest was never written still opens, and the next save writes it" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            removeFile (manifestPath root testPeer)
            stored <- loaded root
            reportPending (storedReport stored) `shouldBe` map fst (Map.toAscList (storedTxs stored))
            storedState stored `shouldBe` historyState h
        it "AC-054 reports a leftover temporary file without treating it as a transaction" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            createDirectoryIfMissing True (root </> ".owl" </> "tmp")
            BS.writeFile (root </> ".owl" </> "tmp" </> "half-written.owl") "OWLOBJ\n{\"format\":1"
            stored <- loaded root
            reportLeftovers (storedReport stored) `shouldBe` [root </> ".owl" </> "tmp" </> "half-written.owl"]
            storedState stored `shouldBe` historyState h
        it
            "NFR-REL-001 a failed write (the folder cannot be created) leaves no transaction and no manifest"
            \root -> do
                h <- closingHistory
                case recordedTxs h of
                    (g, es) : _ -> do
                        Id probe <- generateId
                        createDirectoryIfMissing True (objectsDir root)
                        -- オブジェクトを置くフォルダの名前に、ファイルを置いておく
                        BS.writeFile (objectsDir root </> take 2 (UUID.toString probe)) "blocked"
                        appendTx root testPeer [] g es `returnsSatisfying` \case
                            Left (StoreFailed _) -> True
                            _ -> False
                        storedTxCount root `shouldReturn` 0
                        doesFileExist (manifestPath root testPeer) `shouldReturn` False
                        doesDirectoryExist (lockDir root) `shouldReturn` False
                        stored <- loaded root
                        storedState stored `shouldBe` emptyBookState
                    [] -> expectationFailure "empty history"
