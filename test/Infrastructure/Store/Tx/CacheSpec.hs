-- | 状態キャッシュ（設計書 9.13.1・12.4）のテスト。
module Infrastructure.Store.Tx.CacheSpec (spec) where

import Control.Monad (replicateM_)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import System.Directory (doesFileExist, getModificationTime, removeFile, setModificationTime)
import Test.Hspec

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book
import Infrastructure.Store.Object (objectPath)
import Infrastructure.Store.StateCache (stateCachePath)
import Infrastructure.Store.Tx hiding (appendTx)
import Infrastructure.Store.Tx.Fixture
import Support.Fixtures (expectJust, lastOf)
import Support.Heap (deferredWithin)
import Support.History
import Support.Store (testKeys, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "P-14 9.13 DEC-019 状態キャッシュからの追加再生" $ do
        it "P-14 replaying from the cache at the start, the middle and the end equals a full replay" \_ -> do
            h <- richHistory
            let
                txs = recordedTxs h
                n = length txs
            n `shouldSatisfy` (> 3)
            for_ (Set.toList (Set.fromList [1, n `div` 3, n `div` 2, n - 1])) \k -> withTempDir \root -> do
                let
                    (earlier, later) = splitAt k txs
                saveAll root earlier
                _ <- loaded root
                -- 分割点までの状態がキャッシュに書かれている（キャッシュを使わない比較にならないように）
                doesFileExist (stateCachePath root) `shouldReturn` True
                tip <- txId . fst <$> lastOf "the transactions before the split" earlier
                saveAll' root [tip] later
                cached <- loaded root
                full <- loadBookFull testKeys root testPeer >>= either (fail . show) pure
                storedState cached `shouldBe` storedState full
                storedState full `shouldBe` historyState h

    describe "12.4 NFR-PRF-006 NFR-SEC-016 状態キャッシュが覆うオブジェクトは、バイト列が同じときだけ検証を省く" $ do
        it
            "FR-VER-006 detects an object swapped while keeping its size and time, even when the cache covers it"
            \root -> do
                h <- closingHistory
                saveAll root (recordedTxs h)
                _ <- loaded root
                stored <- loaded root
                target <- expectJust "a stored transaction" (listToMaybe (Map.elems (storedTxs stored)))
                let
                    file = objectPath root (stxObject target)
                modified <- getModificationTime file
                size <- BS.length <$> BS.readFile file
                -- 大きさと更新日時を保ったまま中身を壊す
                BS.writeFile file (BS.replicate size 0)
                setModificationTime file modified
                again <- loadBook testKeys root testPeer
                either (const True) (const False) again `shouldBe` True
                full <- loadBookFull testKeys root testPeer
                either (const True) (const False) full `shouldBe` True
        it "reads and verifies an object whose size changed, even when the cache covers it" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            stored <- loaded root
            target <- expectJust "a stored transaction" (listToMaybe (Map.elems (storedTxs stored)))
            let
                file = objectPath root (stxObject target)
            BS.appendFile file "x"
            reread <- loadBook testKeys root testPeer
            either (const True) (const False) reread `shouldBe` True
        it "writes the objects into the cache and takes every one from it on the next opening" \root -> do
            h <- closingHistory
            saveAll root (recordedTxs h)
            first' <- loaded root
            cachedBefore <- BS.readFile (stateCachePath root)
            second <- loaded root
            -- すべてキャッシュから取れたので、書き直さない
            BS.readFile (stateCachePath root) `shouldReturn` cachedBefore
            storedTxs second `shouldBe` storedTxs first'
            storedState second `shouldBe` storedState first'

    describe "12.4 NFR-PRF-006 読み込んだ値は計算し終えていて、復号の途中のデータをつかまない" $ do
        for_ [("without the state cache", 1 :: Int), ("from the state cache", 2)] \(from, openings) ->
            it ("keeps no deferred value in the transactions opened " <> from) \root -> do
                h <- richHistory
                saveAll root (recordedTxs h)
                -- 記録のときに書かれたキャッシュを消し、最初の読込で全件を再生させる
                removeFile (stateCachePath root)
                replicateM_ (openings - 1) (loaded root)
                stored <- loaded root
                Map.size (storedTxs stored) `shouldSatisfy` (> 3)
                fmap
                    (Set.toList . Set.fromList . concat)
                    (traverse (deferredWithin 50) (Map.elems (storedTxs stored)))
                    `shouldReturn` []
        it "keeps no deferred value in the state taken from the cache" \root -> do
            h <- richHistory
            saveAll root (recordedTxs h)
            _ <- loaded root
            stored <- loaded root
            fmap (Set.toList . Set.fromList) (deferredWithin 5000 (storedState stored)) `shouldReturn` []
