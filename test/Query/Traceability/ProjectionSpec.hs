-- | Tx が変えた部分だけから作る射影（設計書 12.4）のテスト。
module Query.Traceability.ProjectionSpec (spec) where

import Data.Foldable (for_, toList)
import Data.Maybe (mapMaybe)
import Test.Hspec
import Test.QuickCheck

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (applyEvent, emptyBookState)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (LineId (..))
import Query.ReportBreakdowns (reportBreakdowns)
import Query.Traceability
import Query.Traceability.Fixture
import Support.History (History (..), closingHistory, richHistory)

import Domain.Ledger.Journal qualified as Journal
import Domain.Reconciliation qualified as Reconciliation


spec :: Spec
spec = do
    describe "12.4 NFR-PRF-006 Tx が変えた部分だけから作る射影" $ do
        it "equals the projection that rebuilds every relation and node at every transaction" $ do
            (scenarioHistory, _, _) <- scenario
            histories <- sequenceA [pure scenarioHistory, richHistory, closingHistory]
            for_ histories \history -> do
                let
                    txs = [(header, toList events) | (header, events) <- historyTxs history]
                incremental <- either (fail . show) pure (projectTrace txs)
                full <- either (fail . show) pure (projectTraceFull txs)
                -- 比べるものがあること（空どうしの一致にしない）
                projectionEdges full `shouldSatisfy` (not . null)
                Map.size (projectionNodes full) `shouldSatisfy` (> 0)
                projectionEdges incremental `shouldBe` projectionEdges full
                projectionNodes incremental `shouldBe` projectionNodes full
                incremental `shouldBe` full

        it "12.4 FR-TRC-011 follows a pair whose journal entry is gone, as rebuilding every relation does" do
            history <- richHistory
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
                paired =
                    [ entry
                    | (_, events) <- txs
                    , ReconciliationEvent (Reconciliation.ItemsPaired _ pair) <- events
                    , let
                        LineId entry _ = Reconciliation.pairLine pair
                    ]
            paired `shouldNotBe` []
            for_ paired \entry -> do
                let
                    gone =
                        [ (h, es <> [JournalEvent (Journal.JournalDraftDiscarded entry) | n == length txs])
                        | (n, (h, es)) <- zip [1 ..] txs
                        ]
                full <- either (fail . show) pure (projectTraceFull gone)
                projectTrace gone `shouldBe` Right full

    describe "12.4 差分の射影の宣言：グループが読む部分・イベントが変える部分" $ do
        recorded <- runIO (traverse (fmap historyTxs) [fmap fst3 scenario, richHistory, closingHistory])
        let
            histories = map withFollowUps recorded
        let
            pool = concat histories
        it "the fixtures change reconciliations (so the checks below cover the reconciliation group)" $
            any isReconciliationEvent (concatMap (toList . snd) pool) `shouldBe` True
        it "the fixtures change every kind of record that is rebuilt by its ID" $ do
            let
                kinds = Set.fromList (mapMaybe followedKind (concatMap (toList . snd) pool))
            kinds `shouldBe` Set.fromList [minBound .. maxBound]
        it "a group gives the same relations and nodes on two states whose declared parts are equal" $
            checkCoverage $
                forAll (elements histories >>= shuffledHistory) $
                    \txs ->
                        let
                            -- イベント 1 件ごとの前後の状態（Tx ごとにまとめると、宣言の漏れが同じ Tx の別の変更に隠れる）
                            states = scanl applyEvent emptyBookState (concatMap snd txs)
                            pairs = zip states (drop 1 states)
                            breakdowns = reportBreakdowns txs
                            groupsAgree earlier later =
                                and
                                    [ edges == edges'
                                    | ((parts, edges), (_, edges')) <-
                                        zip (edgeGroupsOf breakdowns earlier) (edgeGroupsOf breakdowns later)
                                    , all (\p -> samePart p earlier later) parts
                                    ]
                                    && and
                                        [ nodes == nodes'
                                        | ((parts, nodes), (_, nodes')) <- zip (nodeGroupsOf earlier) (nodeGroupsOf later)
                                        , all (\p -> samePart p earlier later) parts
                                        ]
                            -- 宣言した部分が同じで、ほかの部分が違う組がある（含意が空虚でない）
                            informative =
                                or
                                    [ any (\p -> not (samePart p earlier later)) [minBound .. maxBound]
                                        && any (\(parts, _) -> all (\p -> samePart p earlier later) parts) (edgeGroupsOf breakdowns earlier)
                                    | (earlier, later) <- pairs
                                    ]
                        in
                            cover 50 informative "some group kept its parts while others changed" $
                                all (uncurry groupsAgree) pairs
        it "an event changes only the parts it declares" $
            checkCoverage $
                forAll (elements histories >>= shuffledHistory) $
                    \txs ->
                        let
                            steps =
                                [ step
                                | (start, (_, events)) <- zip (statesOf txs) txs
                                , step <- zip (scanl applyEvent start events) events
                                ]
                            unchanged (state, event) =
                                and
                                    [ samePart p state (applyEvent state event)
                                    | p <- [minBound .. maxBound]
                                    , p `notElem` toList (partsChangedBy event)
                                    ]
                        in
                            cover 80 (not (null steps)) "some events" $
                                all unchanged steps
        it
            "an event of a context that no group reads rebuilds nothing (storage, legal retention, contracts)"
            $ do
                let
                    unread =
                        [ event
                        | event <- concatMap (toList . snd) pool
                        , case event of
                            StorageEvent _ -> True
                            PreservationEvent _ -> True
                            ContractEvent _ -> True
                            _ -> False
                        ]
                length unread `shouldSatisfy` (> 0)
                Set.unions (map partsChangedBy unread) `shouldBe` Set.empty
        it "the incremental projection equals the full one on random event sequences" $
            checkCoverage $
                withNumTests 200 $
                    forAll (elements histories >>= shuffledHistory) $
                        \txs ->
                            let
                                events = concatMap snd txs
                            in
                                cover 15 (any isReconciliationEvent events) "with reconciliations"
                                    $ cover 30 (length events < length (concatMap (toList . snd) pool) `div` 2) "most events dropped"
                                    $ projectTrace txs === projectTraceFull txs
