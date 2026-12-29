module Query.HistorySpec (spec) where

import Data.Foldable (toList)
import Data.Time.Calendar (fromGregorian)
import Data.Traversable (for)
import Test.Hspec

import Application.Command.Book.CreateBook
import Application.Command.Env
import Application.Command.Fact.RecordFact
import Application.Port.Fact.RecordFact
import Domain.Book hiding (createBook)
import Domain.Book.Merge (Merged (..))
import Domain.Book.Merge.Fixture
import Domain.Book.Reporting (bookReportContext)
import Domain.Event (DomainEvent (..))
import Domain.Membership (MembershipEvent (PeerRevoked), currentMember)
import Query.History
import Query.Traceability.Projection (projectTrace, projectionState)
import Support.AppFixtures
import Support.Fixtures (why)
import Support.History (History (..), richHistory)

import Domain.Fact qualified as F
import Domain.Reporting qualified as Report


spec :: Spec
spec = do
    it
        "AC-035 P-10 FR-RPT-017 INV-013 the state and trial balance at Tx T stay the same after later Txs are added (--at T), at every T"
        $ do
            h <- richHistory
            let
                txs = map (fmap toList) (historyTxs h)
                trialAt t state = do
                    reportContext <- either (Left . show) Right (bookReportContext [] state)
                    either
                        (Left . show)
                        Right
                        ( Report.report
                            reportContext
                            ( Report.ReportSpec
                                Report.TrialBalance
                                (Report.AsOfDay (fromGregorian 2027 12 31))
                                Report.PostedOnly
                                t
                                1
                            )
                        )
            length txs `shouldSatisfy` (> 10)
            reports <-
                for (zip [1 ..] txs) \(k, (header, _)) -> do
                    let
                        t = txId header
                        known = asRecordedAt (AtTransaction t) (take k txs)
                        later = asRecordedAt (AtTransaction t) txs
                    later `shouldBe` known
                    case known of
                        Left e -> expectationFailure (show e) *> pure False
                        Right state -> do
                            let
                                trial = trialAt t state
                            either (const (pure ())) (\_ -> (trialAt t <$> later) `shouldBe` Right trial) trial
                            pure (either (const False) (const True) trial)
            -- 試算表を作れた時点がある（作れない時点だけで空虚に成功しない）
            length (filter id reports) `shouldSatisfy` (> 5)
    it "FR-DST-011 9.11.7 shows a resolved book as it is, at the resolution and in the trace" $ do
        (h, fact) <- base
        kept <- stored <$> fork 300 (revising fact) (historyState h)
        dropped <- stored <$> fork 301 (retracting fact) (historyState h)
        let
            revoking = MembershipEvent (PeerRevoked dummyPeer why Nothing)
            txs = baseTxs h <> [kept, fmap (<> [revoking]) dropped]
        resolved <- resolving 310 (fst kept) txs
        let
            history = txs <> [(mergedTx resolved, [])]
        currentMember dummyPeer (bookMembership (mergedState resolved)) `shouldBe` Nothing
        asRecordedAt (AtTransaction (txId (mergedTx resolved))) history
            `shouldBe` Right (mergedState resolved)
        (projectionState <$> projectTrace history) `shouldBe` Right (mergedState resolved)
    it "FR-HIS-014 AC-071 includes the known time of error assessments, defaulted when omitted" $ do
        (s, i) <- proposedAssessment
        knowledgeAt (fromGregorian 2027 3 1) s
            `shouldSatisfy` elem (KnownErrorAssessment i (F.DefaultedToRecordedDay (fromGregorian 2027 3 1)))
        knowledgeAt (fromGregorian 2027 2 28) s
            `shouldSatisfy` notElem (KnownErrorAssessment i (F.DefaultedToRecordedDay (fromGregorian 2027 3 1)))
    it "AC-038 FR-HIS-014 distinguishes a late entry from knowledge declared at the prior date" $ do
        genesis <- expectCommitted (createBook (envOn 1) emptyBookState createRequest)
        let
            date = fromGregorian 2027 2 28
        late <-
            expectCommitted
                ( recordFact
                    (envOn 2)
                    (committedState genesis)
                    (RecordFactRequest (Just date) purchaseContent F.AsConfirmed "請求書")
                )
        let
            tx c = (committedTx c, toList (committedEvents c))
            history = [tx late, tx genesis]
            recordedBefore = asRecordedAt (AtTransaction (txId (committedTx genesis))) history
        fmap (F.allFacts . bookFacts) recordedBefore `shouldBe` Right []
        asRecordedAt (AtTransaction (txId (committedTx late))) history
            `shouldBe` Right (committedState late)
        case knowledgeAt date (committedState late) of
            [KnownRevision _ rev] -> F.revisionKnownOn rev `shouldBe` F.Declared date
            other -> expectationFailure (show other)
        knowledgeAt (fromGregorian 2027 2 27) (committedState late) `shouldBe` []
