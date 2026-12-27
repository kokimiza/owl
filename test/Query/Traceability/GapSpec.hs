-- | 由来と不足の明示、参照の完全性、異常系（FR-TRC-025・006・007）のテスト。
module Query.Traceability.GapSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (fromWords)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book (applyEvent, bookEvidence, bookStorage, emptyBookState)
import Domain.Clearing (AllocationInput (..), ClearingInput (..), createClearing)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal
    ( DraftInput (..)
    , EntryKind (..)
    , JournalEvent (..)
    , LineId (..)
    , Origin (..)
    , createDraftEntry
    )
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Digest (sha256Text)
import Domain.Shared.Id (Id (..))
import Domain.Shared.Money (Currency (JPY), Money (..), mkPositive)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability
import Query.Traceability.Fixture
import Support.Fixtures (expectJust, expectRight)
import Support.History (History (..), richHistory)

import Domain.Clearing qualified as Clearing
import Domain.Evidence qualified as Evidence
import Domain.Storage qualified as Storage
import Support.Fixtures qualified as Fixtures


spec :: Spec
spec = do
    describe "FR-TRC-025 由来と不足の明示（AC-030）" $ do
        it "provenance walks journal, decision and fact, and names the missing evidence" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            let
                result = provenance projection (EntityNode (RefJournal bought))
            map nodeKindOf (provenancePath result) `shouldBe` [JournalNode, DecisionNode, FactNode]
            provenanceGaps result `shouldSatisfy` elem EvidenceMissing

        it "FR-TRC-025 ST4 names what the checks of the original last found" $ do
            state <- historyState <$> richHistory
            evidence <- expectJust "evidence" (listToMaybe (Evidence.findAllEvidence (bookEvidence state)))
            let
                place = Fixtures.mkId 901
                at = UTCTime (fromGregorian 2027 4 1) 0
                input =
                    Storage.LocationInput
                        (Evidence.evidenceId evidence)
                        (Evidence.artifactId (Evidence.originalArtifact evidence))
                        (Fixtures.mkId 902)
                        (Storage.SealedLocator "")
                        "owner"
                        1
                unplaced =
                    foldl'
                        applyEvent
                        state
                        [ StorageEvent (Storage.LocationRemoved (Storage.locationId l) Fixtures.why (Fixtures.day 2040 1 1))
                        | l <- Storage.findActiveLocationsOf (Evidence.evidenceId evidence) (bookStorage state)
                        ]
                placed = applyEvent unplaced (StorageEvent (Storage.LocationRegistered place input at))
                expected = Evidence.contentHash evidence
                gapsAfter found =
                    maybe [] summaryGaps
                        . (`nodeSummary` EntityNode (RefEvidence (Evidence.evidenceId evidence)))
                        . projectTraceState
                        $ applyEvent
                            placed
                            ( StorageEvent
                                ( Storage.EvidenceVerified
                                    (Storage.checkContent (Fixtures.mkId 903) place at (declaredUser "owner") expected found)
                                )
                            )
            gapsAfter (Right expected) `shouldBe` [TxUnknown]
            gapsAfter (Right (sha256Text "別の内容")) `shouldSatisfy` elem EvidenceFileAltered
            gapsAfter (Left (Storage.Failed Storage.ObjectNotFound)) `shouldSatisfy` elem EvidenceFileMissing
            gapsAfter (Left (Storage.Failed Storage.StorageUnreachable)) `shouldSatisfy` elem EvidenceNotChecked

        it "a projection from state alone names the unknown recording Tx as a gap" $ do
            (history, bought, _) <- scenario
            let
                projection = projectTraceState (historyState history)
                result = provenance projection (EntityNode (RefJournal bought))
            provenanceGaps result `shouldSatisfy` elem TxUnknown
            all (isJust . edgeRecordedIn) (projectionEdges projection) `shouldBe` False

    describe "FR-TRC-006 FR-TRC-007 参照の完全性と循環の検出" $ do
        it "reports a dangling reference instead of hiding it" $ do
            let
                unknownDecision = Id (fromWords 0 0 0 4242)
                entryId' = Id (fromWords 0 0 0 4243)
            draft <-
                expectRight
                    "draft"
                    ( createDraftEntry
                        entryId'
                        DraftInput {
                            diKind = Regular
                            , diDate = fromGregorian 2027 2 10
                            , diDescription = "dangling"
                            , diLines = []
                            , diOrigin = FromDecisions (unknownDecision :| [])
                            , diPostingKey = Nothing
                            , diReversal = Nothing
                            }
                    )
            let
                state = applyEvent emptyBookState (JournalEvent (JournalDrafted draft))
                projection = projectTraceState state
            traceProblems projection
                `shouldSatisfy` any \case
                    DanglingReference _ -> True
                    _ -> False
            summary <-
                maybe (fail "no summary") pure (nodeSummary projection (EntityNode (RefDecision unknownDecision)))
            summaryStatus summary `shouldBe` NodeMissing
            summaryGaps summary
                `shouldSatisfy` elem (DanglingReferenceGap (EntityNode (RefDecision unknownDecision)))

        it "reports a cycle in Allocates" $ do
            let
                lineA = LineId (Id (fromWords 0 0 0 11)) 1
                lineB = LineId (Id (fromWords 0 0 0 12)) 1
            amount <- expectRight "amount" (mkPositive (Money JPY 100))
            clearing <-
                expectRight
                    "clearing"
                    ( createClearing
                        (Id (fromWords 0 0 0 13))
                        Nothing
                        ClearingInput {
                            ciAccount = Id (fromWords 0 0 0 14)
                            , ciAppliedOn = fromGregorian 2027 2 28
                            , ciAllocations =
                                [ AllocationInput lineA lineB amount
                                , AllocationInput lineB lineA amount
                                ]
                            , ciMemo = Nothing
                            }
                    )
            let
                state = applyEvent emptyBookState (ClearingEvent (Clearing.ClearingRecorded clearing))
            traceProblems (projectTraceState state)
                `shouldSatisfy` any \case
                    CyclicRelation Allocates _ -> True
                    _ -> False

        it "the rich history has no self-reference or forbidden cycle" $ do
            history <- richHistory
            projection <- projectionOf history
            traceProblems projection
                `shouldSatisfy` all \case
                    DanglingReference _ -> True
                    _ -> False

    describe "異常系：問い合わせと履歴の検証" $ do
        it "rejects an unknown root" $ do
            (history, _, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal (Id (fromWords 9 9 9 9))))) projection
                `shouldSatisfy` \case
                    Left (UnknownNode _) -> True
                    _ -> False

        it "rejects a negative depth and a non-positive limit" $ do
            (history, bought, _) <- scenario
            projection <- projectionOf history
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphDepth = -1} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False
            explore (defaultGraphQuery (EntityNode (RefJournal bought))) {graphLimitPerNode = 0} projection
                `shouldSatisfy` \case
                    Left (InvalidGraphQuery _) -> True
                    _ -> False

        it "rejects a history with a duplicated Tx" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (txs <> take 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "rejects a history whose parent Tx is missing" $ do
            (history, _, _) <- scenario
            let
                txs = [(header, toList events) | (header, events) <- historyTxs history]
            projectTrace (drop 1 txs)
                `shouldSatisfy` \case
                    Left (InvalidHistory _) -> True
                    _ -> False

        it "an empty history projects to an empty graph" $ do
            projection <- either (fail . show) pure (projectTrace [])
            projectionEdges projection `shouldBe` []
            Map.null (projectionNodes projection) `shouldBe` True
