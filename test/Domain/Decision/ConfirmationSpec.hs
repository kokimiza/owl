-- | 確定の条件・方針・根拠の事実（設計書 6.7、D1〜D8）のテスト。
module Domain.Decision.ConfirmationSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll)

import Data.Map.Strict qualified as Map

import Domain.Book.Account (Side (..))
import Domain.Decision hiding (decisionId)
import Domain.Decision.Fixture
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..))
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (decisionId, eid, line)

import Domain.Fact qualified as F
import Domain.Ledger.Journal qualified as J
import Domain.Policy qualified as P


spec :: Spec
spec = do
    describe "D3 D4 D7 FR-DEC-001 FR-DEC-007 AC-010" $ do
        it "records proposal and confirmation with a draft and preserves policy, reasons and fact revisions" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) input target) emptyDecisionState) $ \effects -> do
                    case effects of
                        [ DecisionChanged (DecisionProposed _)
                            , DecisionChanged (DecisionConfirmed _)
                            , DecisionJournal (J.JournalDrafted entry)
                            ] -> do
                                J.origin entry `shouldBe` J.FromDecisions (decisionId 1 :| [])
                                J.entryStatus entry `shouldBe` J.Draft
                        _ -> expectationFailure ("expected decision and draft events: " <> show effects)
                    let
                        saved = findDecision (decisionId 1) (decisionState emptyDecisionState effects)
                    decisionPolicy <$> saved `shouldBe` Just (Just (PolicyRef P.defaultPolicyId 1))
                    decisionBasedOn <$> saved `shouldBe` Just (Map.singleton fact 1)
                    -- 定型の処理の理由は文を作らずに記録する（言葉は表示側が決める）
                    decisionReason <$> saved `shouldBe` Just PolicyRoutine
                    decisionBasisFacts <$> saved `shouldBe` Just [("資料", "請求書")]
        it
            "FR-DEC-001 tells the amount it settled: the calculation, else the debits, and nothing without a posting"
            $ withContext
            $ \context -> do
                let
                    amountOf decided = do
                        effects <-
                            expectRight "decision" (decide context (ProposeDecision (decisionId 1) decided) emptyDecisionState)
                        decisionAmount
                            <$> expectJust "saved" (findDecision (decisionId 1) (decisionState emptyDecisionState effects))
                amountOf input `shouldReturn` Just (yen 100)
                amountOf
                    input {
                        inputOutcome =
                            Postings (line supplies Debit 60 :| [line supplies Debit 40, line payable Credit 90]) Nothing
                        }
                    `shouldReturn` Just (yen 100)
                amountOf input {inputCalculation = Just (Calculation "定額法" [] [] (yen 70) Nothing)}
                    `shouldReturn` Just (yen 70)
                amountOf noPosting `shouldReturn` Nothing
        it "reports unbalanced entries and missing accounts together" $
            withContext $ \context -> do
                let
                    bad = input {inputOutcome = Postings (line (mkId 0) Debit 100 :| [line payable Credit 99]) Nothing}
                decide context (RecordDecision (decisionId 1) bad target) emptyDecisionState
                    `shouldBe` Left
                        [ DecisionPostingError (J.Unbalanced (yen 100) (yen 99))
                        , DecisionPostingError (J.UnknownAccountOnLine 1 (mkId 0))
                        ]
        it "requires a journal target for postings and rejects an unused target for non-recognition" $
            withContext $ \context -> do
                decide context (RecordDecision (decisionId 1) input Nothing) emptyDecisionState
                    `shouldRejectWith` MissingJournalTarget
                decide context (RecordDecision (decisionId 1) noPosting target) emptyDecisionState
                    `shouldRejectWith` UnexpectedJournalTarget
        it "does not partially confirm when immediate posting is rejected for a closed date" $
            withContext $ \context -> do
                let
                    jan = input {inputEffectiveOn = day 2027 1 20}
                decide
                    context
                    ( RecordDecision
                        (decisionId 1)
                        jan
                        (Just (JournalTarget (eid 1) J.Regular "仕入" True Nothing [] Nothing))
                    )
                    emptyDecisionState
                    `shouldSatisfy` (\case Left [DecisionPostingError (J.PeriodClosed _)] -> True; _ -> False)
        it "exercises allowed and rejected postings across the balance boundary" $
            checkCoverage $
                forAll (chooseInteger (99, 100)) $ \credit ->
                    cover 40 (credit == 100) "balanced" $
                        cover 40 (credit /= 100) "unbalanced" $
                            withContext $ \context ->
                                case decide
                                    context
                                    ( RecordDecision
                                        (decisionId 1)
                                        input {inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit credit]) Nothing}
                                        target
                                    )
                                    emptyDecisionState of
                                    Right [DecisionChanged _, DecisionChanged _, DecisionJournal _] -> credit `shouldBe` 100
                                    Left [DecisionPostingError (J.Unbalanced _ _)] -> credit `shouldBe` 99
                                    result -> expectationFailure ("unexpected posting result: " <> show result)

    describe "D5 D6 D8 FR-POL-006 FR-DEC-004 FR-TRC-006" $ do
        it "requires both manual designation and an explicit reason for unsupported treatment" $
            withContext $ \context -> do
                let
                    unsupported = input {inputTreatment = P.OtherTreatment "特別処理"}
                decide context (RecordDecision (decisionId 1) unsupported target) emptyDecisionState
                    `shouldRejectWith` ManualDecisionRequired
                decide
                    context
                    (RecordDecision (decisionId 1) unsupported {inputManual = True} target)
                    emptyDecisionState
                    `shouldRejectWith` DecisionReasonRequired
                withEffects
                    ( decide
                        context
                        (RecordDecision (decisionId 1) unsupported {inputManual = True, inputReason = Just why} target)
                        emptyDecisionState
                    )
                    $ \effects ->
                        decisionIsManual <$> findDecision (decisionId 1) (decisionState emptyDecisionState effects)
                            `shouldBe` Just True
        it "requires a reason for non-recognition and creates no journal for it" $
            withContext $ \context -> do
                decide
                    context
                    (RecordDecision (decisionId 1) noPosting {inputReason = Nothing} Nothing)
                    emptyDecisionState
                    `shouldRejectWith` DecisionReasonRequired
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \effects ->
                    effects
                        `shouldSatisfy` ( \case
                                            [DecisionChanged (DecisionProposed _), DecisionChanged (DecisionConfirmed _)] -> True
                                            _ -> False
                                        )
        it "rejects missing targets" $
            withContext $ \context -> do
                let
                    missing = RefFact (mkId 612)
                decide
                    context
                    (ProposeDecision (decisionId 1) input {inputSubjects = RefFact fact :| [missing]})
                    emptyDecisionState
                    `shouldRejectWith` DecisionSubjectUnavailable missing

    describe "D1 D2 F3 F5 FR-EVT-008 FR-DEC-009 FR-DEC-010" $ do
        it "retains original decisions and the supersession reason without modifying journals" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \oldEffects -> do
                    let
                        old = decisionState emptyDecisionState oldEffects
                    decide context (WithdrawProposal (decisionId 1) why) old
                        `shouldRejectWith` DecisionNotProposed (decisionId 1)
                    withEffects
                        ( decide
                            context
                            ( SupersedeDecision
                                (decisionId 1)
                                (decisionId 2)
                                noPosting {inputChange = Just NotAnAccountingChange}
                                (reason "再判断")
                                Nothing
                            )
                            old
                        )
                        $ \effects -> do
                            let
                                state = decisionState old effects
                            decisionStatus <$> findDecision (decisionId 1) state
                                `shouldBe` Just (Superseded (decisionId 2) (reason "再判断"))
                            decisionOutcome <$> findDecision (decisionId 1) state `shouldBe` Just (inputOutcome noPosting)
                            decisionStatus <$> findDecision (decisionId 2) state `shouldBe` Just Confirmed
                            decide context (SupersedeDecision (decisionId 1) (decisionId 3) noPosting why Nothing) state
                                `shouldRejectWith` DecisionNotConfirmed (decisionId 1)
        it "derives staleness after revisions and retractions and prevents confirmation of a stale proposal" $
            withContext $ \context ->
                withEffects (decide context (RecordDecision (decisionId 1) noPosting Nothing) emptyDecisionState) $ \effects -> do
                    let
                        state = decisionState emptyDecisionState effects
                    let
                        facts = decisionFacts context
                    let
                        changed command =
                            foldl' F.applyEvent facts
                                <$> F.decide (F.FactContext (const True) emptyCounterparties Recording) command facts
                    case ( changed
                            (F.ReviseFact (F.KnowledgeInput (day 2027 4 12) Nothing) fact F.CorrectsRecord factContent why)
                         , changed (F.RetractFact (F.KnowledgeInput (day 2027 4 12) Nothing) fact why)
                         ) of
                        (Right revised, Right retracted) -> do
                            staleDecisions revised (const True) state `shouldBe` [(decisionId 1, FactRevisionChanged fact 1 2)]
                            staleDecisions retracted (const True) state `shouldBe` [(decisionId 1, DecisionFactRetracted fact)]
                            withEffects (decide context (ProposeDecision (decisionId 2) noPosting) state) $ \proposal ->
                                decide
                                    context {decisionFacts = revised}
                                    (ConfirmDecision (decisionId 2) Nothing)
                                    (decisionState state proposal)
                                    `shouldRejectWith` DecisionBasisChanged
                        result -> expectationFailure ("fact change rejected: " <> show result)
