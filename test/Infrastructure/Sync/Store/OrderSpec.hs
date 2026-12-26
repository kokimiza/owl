-- | 受信の順序と重複によらない昇格（FR-SYN-006）と、欠落の補完のテスト。
module Infrastructure.Sync.Store.OrderSpec (spec) where

import Control.Monad (forM)
import Data.Foldable (for_)
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import System.FilePath ((</>))
import Test.Hspec
import Test.QuickCheck
    ( counterexample
    , elements
    , forAll
    , generate
    , ioProperty
    , isSuccess
    , maxSuccess
    , quickCheckWithResult
    , shuffle
    , stdArgs
    , suchThat
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Map.Strict qualified as Map
import Data.UUID.Types qualified as UUID

import Domain.Book hiding (createBook)
import Domain.Shared.Id (Id (..))
import Infrastructure.IdGen (generateId)
import Infrastructure.Store.Layout (readStrict)
import Infrastructure.Store.Pack (decodePack, packFiles)
import Infrastructure.Store.Tx (StoredBook (..), StoredTx (..), storedTips)
import Infrastructure.Sync.Store
import Infrastructure.Sync.Store.Fixture
import Support.Fixtures (expectJust, lastOf)
import Support.History (closingHistory)
import Support.Store (otherPeer, testKeys, testPeer)
import Support.TempDir (withTempDir)


spec :: Spec
spec = parallel $ around withTempDir do
    describe "P-18 FR-SYN-006 FR-SYN-004 受信の順序と重複によらない昇格" do
        it "promotes the same object set to the same canonical store in any order with duplicates" \root -> do
            h <- smallHistory
            let
                txs = recordedTxs h
            saveAll root txs
            source <- loaded root
            inventory <- syncInventory root
            length inventory `shouldBe` length txs
            let
                objectOfTx = Map.map stxObject (storedTxs source)
                -- 親より先に届いた Tx があるか（順序の乱れの確認）
                childBeforeParent order =
                    or
                        [ indexOf child < indexOf parentOid
                        | (header, _) <- txs
                        , parent <- txParents (txLink header)
                        , Just child <- [Map.lookup (txId header) objectOfTx]
                        , Just parentObject <- [Map.lookup parent objectOfTx]
                        , let
                            indexOf oid = fromMaybe maxBound (elemIndex oid order)
                            parentOid = parentObject
                        ]
                receiveAll recipient order duplicates = do
                    saveAll recipient (take 1 txs)
                    let
                        deliveries =
                            concatMap
                                (\(oid, dup) -> oid : [oid | dup])
                                (zip order duplicates)
                                -- 末尾でもう一度まとめて再送する（Anti-Entropy の再照合）
                                <> reverse order
                    promotions <- forM deliveries \objectId -> do
                        bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                        receiveObject testKeys recipient testPeer otherPeer objectId bytes
                            >>= either (fail . show) pure
                    quarantine <- listQuarantine recipient
                    book <- loaded recipient
                    pure (sum (map promotedCount promotions), quarantine, canonicalOf book)
            -- 重複と「親より先に届く子」は生成の段階で必ず含め、各試行で検査する。
            -- 割合を統計で確かめる checkCoverage は最低 100 回走らせ、受信ごとに帳簿を読み直すこのテストを重くする（設計書 13.17）
            result <-
                quickCheckWithResult stdArgs {maxSuccess = 25} $
                    forAll (vectorOf (length inventory) (elements [False, True]) `suchThat` or) \duplicates ->
                        ioProperty do
                            orderA <- generate (shuffle inventory)
                            -- 乱れていなければ（親がすべて先なら）逆順で、子を必ず親より先に届ける
                            orderB <-
                                if childBeforeParent orderA
                                    then generate (shuffle inventory)
                                    else pure (reverse orderA)
                            Id nameA <- generateId
                            Id nameB <- generateId
                            (promotedA, quarantineA, canonicalA) <-
                                receiveAll (root </> ("a-" <> UUID.toString nameA)) orderA duplicates
                            (promotedB, quarantineB, canonicalB) <-
                                receiveAll (root </> ("b-" <> UUID.toString nameB)) orderB (reverse duplicates)
                            pure $
                                counterexample "親より先に届く子がない" (childBeforeParent orderA || childBeforeParent orderB)
                                    .&&. (canonicalA === canonicalOf source)
                                    .&&. (canonicalB === canonicalOf source)
                                    .&&. (quarantineA === [])
                                    .&&. (quarantineB === [])
                                    -- 重複・再送を何度受けても、昇格は新しい Tx の数だけ
                                    .&&. (promotedA === length txs - 1)
                                    .&&. (promotedB === length txs - 1)
            result `shouldSatisfy` isSuccess
    describe "9.5.4 NFR-PRF-006 受け取った大きいオブジェクト" do
        it "packs a large record by itself as soon as it is promoted" \root -> do
            h <- largeHistory
            let
                txs = recordedTxs h
                recipient = root </> "recipient"
            saveAll root txs
            saveAll recipient (take 1 txs)
            source <- loaded root
            wanted <- lastOf "the saved Txs" txs
            large <-
                stxObject <$> expectJust "the large record" (Map.lookup (txId (fst wanted)) (storedTxs source))
            inventory <- syncInventory root
            for_ inventory \objectId -> do
                bytes <- syncObjectBytes root objectId >>= maybe (fail "no bytes") pure
                receiveObject testKeys recipient testPeer otherPeer objectId bytes >>= either (fail . show) pure
            packed <- packFiles recipient >>= traverse (fmap (fmap (map fst) . decodePack) . readStrict)
            packed `shouldBe` [Right [large]]
            book <- loaded recipient
            canonicalOf book `shouldBe` canonicalOf source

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
                for_ (reverse missing) \objectId -> do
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
                            `shouldReturn` Right (Promotion 0 0 0)
                        listQuarantine other `shouldReturn` []
                    [] -> expectationFailure "no missing objects"
