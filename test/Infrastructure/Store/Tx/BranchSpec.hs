-- | 分岐と統合 Tx、告知に使う要約（設計書 9.5.2・9.9.1）のテスト。
module Infrastructure.Store.Tx.BranchSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Env (Committed (..))
import Domain.Book
import Domain.Book.Merge (mergeBranches)
import Domain.Shared.Id (Id (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Manifest
import Infrastructure.Store.Tx hiding (appendTx)
import Infrastructure.Store.Tx.Fixture
import Support.Fixtures (mkId)
import Support.History
import Support.Store (otherPeer, testKeys, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "TS7 9.5.2 FR-DST-009 分岐と統合 Tx" $ do
        it "refuses to write on two tips and accepts the merge transaction of independent branches" \root -> do
            h <- closingHistory
            let
                txs = recordedTxs h
            saveAll root txs
            book <- bookOf txs
            a <- fork 300 "5196" (historyState h)
            appendTx root testPeer (tipOf txs) (committedTx a) (snd (recorded a))
                >>= either (fail . show) (const (pure ()))
            -- もう一方の系列は他の端末で作り、同期で取り込んだものとして、Manifest の末端に加える
            b <- fork 301 "5195" (historyState h)
            digests <- digestsIn root
            bDigest <- placeRaw root otherPeer digests (recorded b)
            m <- manifestOf root book
            Id o <- generateId
            _ <-
                saveManifest
                    testKeys
                    root
                    book
                    o
                    m {
                        manifestTips = Map.insert (txId (committedTx b)) bDigest (manifestTips m)
                        , manifestTxCount = manifestTxCount m + 1
                        }
            diverged <- loaded root
            fmap isDiverged (storedLineage diverged) `shouldBe` Just True
            -- 分岐したままのコマンドの記録は拒否する
            next <- fork 302 "5194" (historyState h)
            appendTx root testPeer [txId (committedTx a)] (committedTx next) (snd (recorded next))
                `returnsSatisfying` \case
                    Left (Stale _ _) -> True
                    _ -> False
            -- 統合の判断（MG1〜MG3）：科目の追加は帳簿全体に効くので競合する
            case mergeBranches (txId (committedTx a)) mempty (storedHistory diverged) of
                Left _ -> pure ()
                Right _ -> expectationFailure "chart changes on both branches must conflict"
            -- 保存の手順だけを確かめる：両方の末端を期待して統合 Tx を保存する
            let
                merge =
                    (committedTx a) {
                        txId = mkId 9100
                        , txLink = Merges (txId (committedTx a) :| [txId (committedTx b)]) [txId (committedTx b)]
                        }
            appendTx root testPeer (storedTips diverged) merge []
                `returnsSatisfying` either (const False) (const True)
            linear <- loaded root
            fmap isDiverged (storedLineage linear) `shouldBe` Just False
            bookHead (storedState linear) `shouldBe` Just (mkId 9100)
            Map.keys . manifestTips <$> manifestOf root book `shouldReturn` [mkId 9100]

    describe "TS8 9.9.1 告知に使う帳簿の要約" $ do
        it
            "announces nothing before the first manifest, then the manifest's number and a new digest each time"
            \root -> do
                manifestAnnouncement testKeys root testPeer `shouldReturn` Nothing
                h <- closingHistory
                case recordedTxs h of
                    first' : second : _ -> do
                        saveAll root [first']
                        one <- manifestAnnouncement testKeys root testPeer
                        saveAll' root [txId (fst first')] [second]
                        two <- manifestAnnouncement testKeys root testPeer
                        fmap fst one `shouldBe` Just 1
                        fmap fst two `shouldBe` Just 2
                        fmap snd one `shouldNotBe` fmap snd two
                        manifestAnnouncement testKeys root otherPeer `shouldReturn` Nothing
                    _ -> expectationFailure "history too short"
