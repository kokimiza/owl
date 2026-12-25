-- | 競合のない統合と、再生・統合 Tx の決定性（設計書 6.5、MG0）のテスト。
module Domain.Book.Merge.DeterminismSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec
import Test.QuickCheck
    ( checkCoverage
    , chooseInt
    , counterexample
    , cover
    , forAll
    , generate
    , ioProperty
    , shuffle
    , vectorOf
    , (.&&.)
    , (===)
    )

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.UUID.Types qualified as UUID

import Application.Command.Env (Committed (..))
import Domain.Book hiding (createBook)
import Domain.Book.Merge
import Domain.Book.Merge.Fixture
import Domain.Shared.Actor (Actor (..))
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Id (Id (..))
import Support.Fixtures (lastOf, mkId)
import Support.History


spec :: Spec
spec = do
    describe "MG0 §6.5 競合のない統合" $ do
        it
            "orders the local branch first, records the incoming order and replays to a state with both changes"
            $ do
                (h, _) <- base
                local <- fork 300 (recordOther "端末Aの記録") (historyState h)
                incoming <- fork 301 (recordOther "端末Bの記録") (historyState h)
                let
                    txs = baseTxs h <> [stored incoming, stored local]
                case mergeAt (committedTx local) txs of
                    Left e -> expectationFailure (show e)
                    Right merged -> do
                        let
                            header = mergedTx merged
                        txLink header
                            `shouldBe` Merges (txId (committedTx local) :| [txId (committedTx incoming)]) [txId (committedTx incoming)]
                        -- 保存した後の読込でも、同じ順序に線形化される
                        fmap lineageOrder (linearize (map fst txs <> [header]))
                            `shouldBe` Right (map fst (baseTxs h) <> [committedTx local, committedTx incoming, header])
                        bookHead (mergedState merged) `shouldBe` Just (txId header)
                        -- 両方の系列の事実が残る（取り込む系列のイベントを、端末の系列の後に適用した結果と同じ）
                        bookFacts (mergedState merged)
                            `shouldBe` bookFacts (foldl' applyEvent (committedState local) (snd (stored incoming)))
                        bookFacts (mergedState merged) `shouldNotBe` bookFacts (committedState local)
                        -- 統合後の帳簿にコマンドを続けられる
                        next <- fork 303 (recordOther "統合後の記録") (mergedState merged)
                        txLink (committedTx next) `shouldBe` Follows (txId header)
        it "AC-085 is deterministic whichever terminal merges" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored a, stored b]
            fmap mergedTx (mergeAt (committedTx a) txs)
                `shouldBe` fmap mergedTx (mergeAt (committedTx b) txs)
        it "rejects a merge when nothing diverged or when the local tip is not a tip" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            b <- fork 301 (recordOther "B") (historyState h)
            mergeAt (committedTx a) (baseTxs h <> [stored a])
                `shouldSatisfy` rejectedWith (== NothingToMerge)
            case historyTxs h of
                (genesis, _) : _ ->
                    mergeAt genesis (baseTxs h <> [stored a, stored b])
                        `shouldSatisfy` rejectedWith (== UnknownLocalTip (txId genesis))
                [] -> expectationFailure "empty history"
        it "rejects stored transactions that cannot be linearized" $ do
            (h, _) <- base
            a <- fork 300 (recordOther "A") (historyState h)
            mergeAt (committedTx a) (drop 1 (baseTxs h) <> [stored a])
                `shouldSatisfy` rejectedWith \case MergeLineage _ -> True; _ -> False

    describe "P-05 INV-009 DR-013 Tx DAG の再生の決定性" $ do
        it
            "P-05 replays the same DAG (two branches and their merge) to the same order and state, whatever the enumeration order and the recorded times"
            $ forAll branchShape \shape -> ioProperty do
                (h, _) <- base
                let
                    seed = 5000 + shapeSeed shape * 10
                (_, left) <- branchOf seed (shapeLeft shape) False (historyState h)
                (_, right) <- branchOf (seed + 5) (shapeRight shape) False (historyState h)
                (leftTip, _) <- lastOf "the left branch" left
                merged <- either (fail . show) pure (mergeAt leftTip (baseTxs h <> left <> right))
                let
                    dag = baseTxs h <> left <> right <> [(mergedTx merged, [])]
                    replay txs = do
                        lineage <- either (Left . show) Right (linearize (map fst txs))
                        let
                            events = Map.fromList [(txId header, es) | (header, es) <- txs]
                            ordered = [(header, Map.findWithDefault [] (txId header) events) | header <- lineageOrder lineage]
                        state <- either (Left . show) Right (replayHistory ordered)
                        pure (map txId (lineageOrder lineage), state)
                    -- 記録日時を Tx の間で入れ替える（順序の根拠にしない）
                    times = map (txRecordedAt . fst) dag
                shuffled <- generate (shuffle dag)
                rotated <- generate (shuffle times)
                let
                    retimed = zipWith (\(header, es) t -> (header {txRecordedAt = t}, es)) dag rotated
                    expected = replay dag
                pure
                    $ counterexample (show (txId leftTip))
                    $ (expected === replay shuffled)
                        .&&. (fmap fst expected === fmap fst (replay retimed))
                        .&&. (fmap snd expected === Right (mergedState merged))

    describe "P-17 FR-DST-010 DEC-008 統合 Tx の決定性" $ do
        it "gives the same merge Tx and state whichever terminal, actor and time merges, in any Tx order" $
            checkCoverage $
                forAll branchShape \shape -> ioProperty do
                    (h, _) <- base
                    let
                        seed = 1000 + shapeSeed shape * 10
                    (_, left) <- branchOf seed (shapeLeft shape) (shapeConflict shape) (historyState h)
                    (_, right) <- branchOf (seed + 5) (shapeRight shape) False (historyState h)
                    leftTip <- txId . fst <$> lastOf "the left branch" left
                    rightTip <- txId . fst <$> lastOf "the right branch" right
                    let
                        txs = baseTxs h <> left <> right
                        digests =
                            Map.fromList
                                [(txId header, sha256Text (T.show (txId header))) | (header, _) <- txs]
                    shuffled <- generate (shuffle txs)
                    let
                        mergedA = mergeBranches leftTip digests shuffled
                        mergedB = mergeBranches rightTip digests (reverse shuffled)
                        accepted = either (const False) (const True) mergedA
                    pure $
                        cover 30 accepted "mergeable branch" $
                            cover 30 (not accepted) "conflicting branch" $
                                (mergedA === mergedB)
                                    .&&. case mergedA of
                                        Right merged ->
                                            -- 統合 Tx は新しい判断を含まず、主体は規則、時刻は固定
                                            txActor (mergedTx merged) === System mergeRule
                                                .&&. txRecordedAt (mergedTx merged)
                                                    === UTCTime (fromGregorian 1970 1 1) 0
                                        Left reason ->
                                            -- 競合する分岐は、どの端末でも同じ理由で拒否される
                                            case left of
                                                (firstTx, _) : _ ->
                                                    reason === BookWideChange (txId firstTx :| [])
                                                [] -> False === True
        it "keeps the derived merge Tx ID stable across versions of the program" $ do
            let
                Id derived = mergeTxId [(mkId 2, sha256Text "b"), (mkId 1, sha256Text "a")]
            UUID.toText derived `shouldBe` "c91ab1f2-960f-8fd7-bf07-0db07a00619e"
        it "derives the merge Tx ID from the parent set alone, and changes it when a parent changes" $
            checkCoverage $
                forAll (vectorOf 4 (chooseInt (1, 100000))) \ns ->
                    let
                        parents =
                            [ (mkId n, sha256Text (T.show n))
                            | n <- ns
                            ]
                    in
                        forAll (shuffle parents) \shuffled ->
                            let
                                changedDigest =
                                    case parents of
                                        (i, _) : rest -> (i, sha256Text "別の内容") : rest
                                        [] -> parents
                                changedParent =
                                    case parents of
                                        (_, d) : rest -> (mkId 999999, d) : rest
                                        [] -> parents
                            in
                                cover 50 (length (Set.fromList ns) == 4) "distinct parents" $
                                    (mergeTxId parents === mergeTxId shuffled)
                                        .&&. (mergeTxId parents /= mergeTxId changedDigest)
                                        .&&. (mergeTxId parents /= mergeTxId changedParent)
