-- | 競合と、三つ以上の系列の統合（設計書 6.5、MG1・MG2）のテスト。
module Domain.Book.Merge.ConflictSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (permutations, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Traversable (for)
import Test.Hspec
import Test.QuickCheck
    ( checkCoverage
    , cover
    , forAll
    , frequency
    , ioProperty
    , shuffle
    , vectorOf
    , (===)
    )

import Data.Set qualified as Set
import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Fact.RetractFact (retractFact)
import Application.Command.Fact.ReviseFact (reviseFact)
import Application.Port.Fact.RetractFact
import Application.Port.Fact.ReviseFact
import Application.Port.Resolve.Input (FactContentRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Merge
import Domain.Book.Merge.Fixture
import Domain.Event (DomainEvent (..), isBookWide, touchedRecords)
import Support.AppFixtures (purchaseContent)
import Support.History


spec :: Spec
spec = do
    describe "MG1 §6.5 同じ記録を両方の系列が変更した" $ do
        it "rejects revising and retracting the same fact on the two branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            mergeAt (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldSatisfy` rejectedWith \case SameRecords (_ :| _) -> True; _ -> False
        it "names exactly the records touched by both branches" $ do
            (h, fact) <- base
            local <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            incoming <-
                fork 301 (\e s -> retractFact e s (RetractFactRequest Nothing fact "二重登録")) (historyState h)
            let
                touched c = Set.fromList (concatMap (toList . touchedRecords) (snd (stored c)))
                shared = Set.intersection (touched local) (touched incoming)
            Set.null shared `shouldBe` False
            mergeAt (committedTx local) (baseTxs h <> [stored local, stored incoming])
                `shouldBe` Left (SameRecords (Set.findMin shared :| drop 1 (Set.toAscList shared)))

    describe "MG2 §6.5 帳簿全体に効く記録と、もう一方の系列の Tx" $ do
        it "rejects a chart change on either branch while the other branch has transactions" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            other <- fork 301 (recordOther "B") (historyState h)
            let
                txs = baseTxs h <> [stored chart, stored other]
            mergeAt (committedTx chart) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
            mergeAt (committedTx other) txs
                `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
        it "classifies chart, period, policy, book and closing events as book-wide and the others not" $ do
            (h, _) <- base
            chart <- fork 300 (addLeaf "5196") (historyState h)
            fact <- fork 301 (recordOther "B") (historyState h)
            map isBookWide (snd (stored chart)) `shouldSatisfy` and
            map isBookWide (snd (stored fact)) `shouldSatisfy` (not . or)
            closing <- closingHistory
            [() | (_, events) <- historyTxs closing, ClosingEvent _ <- toList events]
                `shouldSatisfy` (not . null)
            all isBookWide [e | (_, events) <- historyTxs closing, e@(ClosingEvent _) <- toList events]
                `shouldBe` True

    describe "MG1 MG2 9.11.7 三つ以上の系列の統合" $ do
        it "MG1 finds a record changed by any two of three branches, whichever branch the merge starts from" $ do
            (h, fact) <- base
            for_ (permutations [300, 301, 302]) \case
                [forRevision, forRetraction, forOther] -> do
                    revised <- fork forRevision (revising fact) (historyState h)
                    retracted <- fork forRetraction (retracting fact) (historyState h)
                    other <- fork forOther (recordOther "無関係の記録") (historyState h)
                    let
                        txs = baseTxs h <> [stored revised, stored retracted, stored other]
                    mergeAt (committedTx other) txs
                        `shouldSatisfy` rejectedWith \case SameRecords _ -> True; _ -> False
                    fmap conflictKinds (conflictReport txs)
                        `shouldSatisfy` either (const False) (any \case ConflictSameRecords _ -> True; _ -> False)
                seeds -> expectationFailure (show seeds)
        it "MG1 MG2 finds a conflict with a transaction that two of the three branches share" $
            -- 三つ目の系列の ID が、共有する二つの系列より前でも後でも（土台がどの系列でも）同じ
            for_ [305, 299] \third -> do
                (h, fact) <- base
                revised <- fork 300 (revising fact) (historyState h)
                afterRevision <- sharedBy (committedState revised)
                retracted <- fork third (retracting fact) (historyState h)
                mergeAt
                    (committedTx retracted)
                    (baseTxs h <> [stored revised, stored retracted] <> afterRevision)
                    `shouldSatisfy` rejectedWith \case SameRecords _ -> True; _ -> False
                chart <- fork 300 (addLeaf "5196") (historyState h)
                afterChart <- sharedBy (committedState chart)
                other <- fork third (recordOther "無関係の記録") (historyState h)
                let
                    txs = baseTxs h <> [stored chart, stored other] <> afterChart
                mergeAt (committedTx other) txs
                    `shouldBe` Left (BookWideChange (txId (committedTx chart) :| []))
                -- 競合の確認は、二つの系列が共有する Tx を、どちらの系列にも示す
                fmap
                    (length . filter (elem (txId (committedTx chart)) . snd) . conflictBranches)
                    (conflictReport txs)
                    `shouldBe` Right 2
        it "merges three branches when the shared transaction concerns neither side" $
            for_ [305, 299] \third -> do
                (h, fact) <- base
                revised <- fork 300 (revising fact) (historyState h)
                afterRevision <- sharedBy (committedState revised)
                other <- fork third (recordOther "無関係の記録") (historyState h)
                case mergeAt (committedTx other) (baseTxs h <> [stored revised, stored other] <> afterRevision) of
                    Left e -> expectationFailure (show e)
                    Right merged -> length (txParents (txLink (mergedTx merged))) `shouldBe` 3
        it "MG1 MG2 rejects many branches together exactly when it rejects some two of them" $
            checkCoverage $
                forAll
                    ( (,)
                        <$> vectorOf
                            4
                            (frequency [(5, pure Unrelated), (1, pure Revises), (1, pure Retracts), (1, pure ChangesChart)])
                        <*> shuffle [300 .. 303]
                    )
                    \(changes, seeds) ->
                        ioProperty do
                            (h, fact) <- base
                            tips <- for (zip seeds changes) \(seed, change) -> case change of
                                Unrelated -> stored <$> fork seed (recordOther ("記録" <> T.show seed)) (historyState h)
                                Revises -> stored <$> fork seed (revising fact) (historyState h)
                                Retracts -> stored <$> fork seed (retracting fact) (historyState h)
                                ChangesChart -> stored <$> fork seed (addLeaf ("51" <> T.show (seed - 220))) (historyState h)
                            let
                                mergeOf branches = case branches of
                                    (header, _) : _ -> mergeAt header (baseTxs h <> branches)
                                    [] -> Left NothingToMerge
                                conflicts = rejectedWith \case
                                    SameRecords _ -> True
                                    BookWideChange _ -> True
                                    _ -> False
                                together = conflicts (mergeOf tips)
                            pure
                                $ cover 20 together "conflicting"
                                $ cover 20 (not together) "mergeable"
                                $ together === or [conflicts (mergeOf [a, b]) | a : rest <- tails tips, b <- rest]

    describe "touchedRecords：イベントが言及する記録" $ do
        it "includes the fact a revision changes and excludes accounts" $ do
            (h, fact) <- base
            revised <-
                fork
                    300
                    ( \e s ->
                        reviseFact
                            e
                            s
                            (ReviseFactRequest Nothing fact CorrectsRecord purchaseContent {fcAmount = 1} "金額の誤り")
                    )
                    (historyState h)
            chart <- fork 301 (addLeaf "5196") (historyState h)
            concatMap (toList . touchedRecords) (snd (stored revised)) `shouldSatisfy` (not . null)
            concatMap (toList . touchedRecords) (snd (stored chart)) `shouldBe` []
