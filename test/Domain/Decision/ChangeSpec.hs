-- | 変更区分・訂正・誤謬の評価・期間別の影響額（C1〜C6、RS1〜RS3）のテスト。
module Domain.Decision.ChangeSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)
import Test.QuickCheck (checkCoverage, chooseInteger, cover, forAll, ioProperty, oneof)

import Domain.Book.Account (Side (..))
import Domain.Decision hiding (decisionId)
import Domain.Decision.Fixture
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id (PolicyRef (..))
import Support.Fixtures
import Support.LedgerFixtures (decisionId, eid, given, line, posted, purchase)

import Domain.Ledger.Journal qualified as J
import Domain.Period.FiscalYear qualified as Y
import Domain.Policy qualified as P


spec :: Spec
spec = do
    describe "C1〜C6 FR-CHG-001 AC-068 会計上の変更区分" $ do
        let
            record context i x = decide context (RecordDecision (decisionId i) x Nothing) emptyDecisionState
            supersede context x old = decide context (SupersedeDecision (decisionId 1) (decisionId 2) x (reason "再判断") Nothing) old
            withRecorded context x verify = withEffects (record context 1 x) (verify . decisionState emptyDecisionState)
        it "C1 requires a change category to supersede and records it on the new decision" $
            withContext $ \context ->
                withRecorded context noPosting $ \old -> do
                    supersede context noPosting old `shouldRejectWith` ChangeCategoryRequired
                    withEffects (supersede context noPosting {inputChange = Just NotAnAccountingChange} old) $ \effects ->
                        (decisionChange <$> findDecision (decisionId 2) (decisionState old effects))
                            `shouldBe` Just (Just NotAnAccountingChange)
        it "C6 keeps a decision without a change category as entered" $
            withContext $ \context ->
                withRecorded context noPosting $ \state ->
                    (decisionChange <$> findDecision (decisionId 1) state) `shouldBe` Just Nothing
        it "C3 accepts only confirmed error assessments for an error correction" $
            withContext $ \context0 -> do
                let
                    context = context0 {isConfirmedErrorAssessment = (== mkId 31)}
                    correcting ids = noPosting {inputChange = Just (ErrorCorrection ids)}
                record context 1 (correcting (mkId 32 :| [mkId 31]))
                    `shouldRejectWith` ErrorAssessmentUnavailable (mkId 32)
                record context 1 (correcting (mkId 31 :| [])) `shouldSatisfy` either (const False) (const True)
        it "C4 requires the policy change to name the version applied to the decision" $
            withContext $ \context -> do
                let
                    other = PolicyRef P.defaultPolicyId 2
                    applied = PolicyRef P.defaultPolicyId 1
                record context 1 noPosting {inputChange = Just (PolicyChange other)}
                    `shouldRejectWith` PolicyChangeMismatch other (Just applied)
                record context 1 noPosting {inputChange = Just (PolicyChange applied)}
                    `shouldSatisfy` either (const False) (const True)
        it "C5 accepts an estimate change only when the old decision is an estimate or a measurement" $
            withContext $ \context -> do
                let
                    estimate = noPosting {inputChange = Just EstimateChange}
                withRecorded context noPosting $ \old ->
                    supersede context estimate old `shouldRejectWith` EstimateChangeOnKind NonRecognition
                withRecorded context noPosting {inputKind = Measurement} $ \old ->
                    supersede context estimate old `shouldSatisfy` either (const False) (const True)
                withRecorded context noPosting {inputKind = Estimate} $ \old ->
                    supersede context estimate old `shouldSatisfy` either (const False) (const True)

    describe "K10 C2 FR-COR-011 訂正・差額修正は判断から生成する" $ do
        let
            original = eid 9
            ledger = given (posted original purchase)
            onLedger context = context {decisionLedger = ledger}
            lines900k = line equipment Debit 900000 :| [line payable Credit 900000]
            amend how =
                input {
                    inputEffectiveOn = day 2027 2 20
                    , inputOutcome = Postings lines900k (Just (how original))
                    , inputChange = Just NotAnAccountingChange
                    , inputReason = Just why
                    }
            posting = JournalTarget (eid 1) J.Regular "訂正" True Nothing [] Nothing
        it "C2 requires a change category for an amending decision" $
            withContext $ \context ->
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByAdjustment) {inputChange = Nothing} (Just posting))
                    emptyDecisionState
                    `shouldRejectWith` ChangeCategoryRequired
        it "creates and posts an adjustment from the decision" $
            withContext $ \context ->
                withEffects
                    ( decide
                        (onLedger context)
                        (RecordDecision (decisionId 1) (amend AmendsByAdjustment) (Just posting))
                        emptyDecisionState
                    )
                    $ \effects ->
                        [J.origin e | DecisionJournal (J.JournalDrafted e) <- effects]
                            `shouldBe` [J.AdjustmentOf original (decisionId 1 :| [])]
        it "corrects the whole group from the decision with the reversal ids it was given" $
            withContext $ \context -> do
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByCorrection) (Just posting))
                    emptyDecisionState
                    `shouldRejectWith` DecisionPostingError (J.CorrectionGroupMismatch [original])
                withEffects
                    ( decide
                        (onLedger context)
                        (RecordDecision (decisionId 1) (amend AmendsByCorrection) (Just posting {targetReversals = [eid 2]}))
                        emptyDecisionState
                    )
                    $ \effects ->
                        [J.origin e | DecisionJournal (J.JournalDrafted e) <- effects]
                            `shouldBe` [J.ReversalOf original why, J.CorrectionOf original why (decisionId 1 :| [])]
        it "5.4 an amending decision states its reason even when the policy supports the treatment" $
            withContext $ \context ->
                for_ [AmendsByAdjustment, AmendsByCorrection] \how ->
                    decide
                        (onLedger context)
                        ( RecordDecision
                            (decisionId 1)
                            (amend how) {inputReason = Nothing}
                            (Just posting {targetReversals = [eid 2]})
                        )
                        emptyDecisionState
                        `shouldRejectWith` DecisionReasonRequired
        it "requires an amending decision to post immediately" $
            withContext $ \context ->
                decide
                    (onLedger context)
                    (RecordDecision (decisionId 1) (amend AmendsByAdjustment) (Just posting {targetPost = False}))
                    emptyDecisionState
                    `shouldRejectWith` AmendmentRequiresPosting

    describe "6.17.4 CHK-DEC-02 誤謬の評価の改訂" $
        it "derives staleness when an error assessment it corrects is no longer a confirmed error" $
            withContext $ \context0 -> do
                let
                    context = context0 {isConfirmedErrorAssessment = const True}
                    correcting = noPosting {inputChange = Just (ErrorCorrection (mkId 31 :| []))}
                withEffects (decide context (RecordDecision (decisionId 1) correcting Nothing) emptyDecisionState) $ \effects -> do
                    let
                        state = decisionState emptyDecisionState effects
                    staleDecisions (decisionFacts context) (const True) state `shouldBe` []
                    staleDecisions (decisionFacts context) (const False) state
                        `shouldBe` [(decisionId 1, ErrorAssessmentNotCurrent (mkId 31))]

    describe "RS1〜RS3 FR-CHG-005 期間別影響額" $ do
        let
            proposeWith context changes =
                decide
                    context {isConfirmedErrorAssessment = const True}
                    (ProposeDecision (decisionId 1) (changes restatement))
                    emptyDecisionState
            amounts =
                oneof
                    [ (\n -> (n, n)) <$> chooseInteger (1, 300)
                    , (,) <$> chooseInteger (1, 300) <*> chooseInteger (1, 300)
                    ]
        it "accepts effects that balance per year and agree with the current posting" $
            withContext $ \context ->
                proposeWith context id `shouldSatisfy` either (const False) (const True)
        it "RS1 rejects effects whose debits and credits differ within a year" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [effect 2026 supplies 100, effect 2026 payable (-90)]})
                    `shouldRejectWith` UnbalancedPeriodEffects (fy 2026)
        it "RS1 holds exactly when each year's effects net to zero" $
            checkCoverage $
                forAll amounts $ \(expense, liability) ->
                    let
                        changes i =
                            i {
                                inputOutcome =
                                    Postings (line ownerDraw Debit liability :| [line payable Credit liability]) Nothing
                                , inputPeriodEffects = [effect 2026 supplies expense, effect 2026 payable (negate liability)]
                                }
                    in
                        cover 20 (expense == liability) "balanced" $
                            cover 20 (expense /= liability) "unbalanced" $
                                ioProperty $
                                    withContext $ \context ->
                                        either (const False) (const True) (proposeWith context changes)
                                            `shouldBe` (expense == liability)
        it "RS2 rejects effects on a liability that differ from the current posting" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputOutcome = Postings (line ownerDraw Debit 90 :| [line payable Credit 90]) Nothing})
                    `shouldRejectWith` PeriodEffectsDisagreeWithPostings payable
        it "RS2 requires effects for an asset the current posting touches" $
            withContext $ \context ->
                proposeWith
                    context
                    ( \i ->
                        i {
                            inputOutcome =
                                Postings
                                    (line ownerDraw Debit 100 :| [line payable Credit 100, line bank Credit 5, line ownerDraw Debit 5])
                                    Nothing
                            }
                    )
                    `shouldRejectWith` PeriodEffectsDisagreeWithPostings bank
        it "RS3 rejects effects before a year declared impracticable" $
            withContext $ \context ->
                proposeWith
                    context
                    ( \i ->
                        i {
                            inputImpracticable = Just (fy 2026, why)
                            , inputPeriodEffects = inputPeriodEffects i <> [effect 2025 supplies 10, effect 2025 payable (-10)]
                            , inputOutcome = Postings (line ownerDraw Debit 110 :| [line payable Credit 110]) Nothing
                            }
                    )
                    `shouldRejectWith` EffectBeforeImpracticable (fy 2025)
        it "RS3 accepts effects from the year declared impracticable on" $
            withContext $ \context ->
                proposeWith context (\i -> i {inputImpracticable = Just (fy 2026, why)})
                    `shouldSatisfy` either (const False) (const True)
        it "rejects effects attributed to the decision's own or a later year" $
            withContext $ \context ->
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [effect 2027 supplies 100, effect 2027 payable (-100)]})
                    `shouldRejectWith` EffectYearNotPrior (fy 2027)
        it "rejects an unknown year and an unknown account" $
            withContext $ \context -> do
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = [PeriodEffect (Y.FiscalYearId "FY1999") supplies (yen 0) Nothing]})
                    `shouldRejectWith` UnknownEffectYear (Y.FiscalYearId "FY1999")
                proposeWith
                    context
                    (\i -> i {inputPeriodEffects = inputPeriodEffects i <> [effect 2026 (aid 9999) 0]})
                    `shouldRejectWith` UnknownEffectAccount (aid 9999)
        it "rejects period effects on a decision that is neither an error correction nor a policy change" $
            withContext $ \context -> do
                proposeWith context (\i -> i {inputChange = Just EstimateChange})
                    `shouldRejectWith` PeriodEffectsWithoutRestatement
                proposeWith context (\i -> i {inputChange = Nothing})
                    `shouldRejectWith` PeriodEffectsWithoutRestatement
        it "does not require period effects of an ordinary decision" $
            withContext $ \context ->
                decide context (ProposeDecision (decisionId 1) input) emptyDecisionState
                    `shouldSatisfy` either (const False) (const True)
