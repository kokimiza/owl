-- | Decision のテストに共通の材料。
module Domain.Decision.Fixture
    ( fact
    , factContent
    , withContext
    , input
    , years
    , fy
    , effect
    , restatement
    , noPosting
    , target
    , withEffects
    , decisionState
    )
where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec hiding (context)

import Data.Text qualified as T

import Domain.Book.Account (AccountId, Side (..))
import Domain.Decision hiding (decisionId)
import Domain.Master.Counterparty (emptyCounterparties)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Occasion (Occasion (..))
import Domain.Shared.Ref (EntityRef (..))
import Support.Fixtures
import Support.LedgerFixtures (ctx, eid, line)

import Domain.Fact qualified as F
import Domain.Ledger.Journal qualified as J
import Domain.Period.FiscalYear qualified as Y
import Domain.Policy qualified as P


fact :: F.FactId
fact = mkId 611


factContent :: F.FactContent
factContent =
    F.FactContent
        F.Purchase
        (F.FactDates on Nothing Nothing Nothing Nothing)
        "購入"
        Nothing
        (yen 100)
        []
        Nothing
    where
        on = day 2027 2 9


withContext :: (DecisionContext -> Expectation) -> Expectation
withContext verify = case (initialFact, initialPolicy) of
    (Right factEvents, Right policyEvents) ->
        verify
            DecisionContext {
                decisionFacts = foldl' F.applyEvent F.emptyFactState factEvents
                , decisionPolicies = foldl' P.applyEvent P.emptyPolicyState policyEvents
                , otherSubjectExists = const False
                , decisionPostingContext = ctx
                , decisionLedger = J.emptyLedger
                , isConfirmedErrorAssessment = const False
                , decisionYears = years
                }
    results -> expectationFailure ("fixture commands rejected: " <> show results)
    where
        initialFact =
            F.decide
                (F.FactContext (const False) emptyCounterparties Recording)
                ( F.RecordFact
                    (F.KnowledgeInput (day 2027 4 12) Nothing)
                    fact
                    F.AsConfirmed
                    (F.Manual why)
                    factContent
                )
                F.emptyFactState
        initialPolicy =
            P.decide
                Nothing
                (P.AdoptPolicyVersion P.defaultPolicyId P.defaultPolicyContent (day 2027 1 1) why)
                P.emptyPolicyState


input :: DecisionInput
input =
    DecisionInput {
        inputSubjects = RefFact fact :| []
        , inputKind = Recognition
        , inputTreatment = P.Expense
        , inputOutcome = Postings (line supplies Debit 100 :| [line payable Credit 100]) Nothing
        , inputReason = Nothing
        , inputBasisFacts = [("資料", "請求書")]
        , inputEstimates = []
        , inputCalculation = Nothing
        , inputActor = declaredUser "owner"
        , inputDecidedOn = day 2027 2 10
        , inputEffectiveOn = day 2027 2 9
        , inputManual = False
        , inputChange = Nothing
        , inputPeriodEffects = []
        , inputImpracticable = Nothing
        }


-- | 2025〜2027 年度。
years :: Y.FiscalYearState
years = foldl' add Y.emptyYears [(day y 1 1, day y 12 31) | y <- [2025, 2026, 2027]]
    where
        add state (from, to) = either (error . show) (Y.applyEvent state) (Y.decide (Y.AddFiscalYear from to) state)


fy :: Integer -> Y.FiscalYearId
fy n = case [Y.fiscalYearId y | y <- Y.fiscalYears years, Y.yearStart y == day n 1 1] of
    i : _ -> i
    [] -> Y.FiscalYearId ("missing " <> T.show n)


effect :: Integer -> AccountId -> Integer -> PeriodEffect
effect year account amount = PeriodEffect (fy year) account (yen amount) Nothing


{- | 2026 年度の消耗品費と未払金の計上漏れ 100 を、2027 年度に過年度修正（資本）で訂正する。
期間別影響額は 2026 年度に消耗品費 +100（借方）・未払金 -100（貸方）。
-}
restatement :: DecisionInput
restatement =
    input {
        inputOutcome = Postings (line ownerDraw Debit 100 :| [line payable Credit 100]) Nothing
        , inputReason = Just why
        , inputManual = True
        , inputChange = Just (ErrorCorrection (mkId 31 :| []))
        , inputPeriodEffects = [effect 2026 supplies 100, effect 2026 payable (-100)]
        }


noPosting :: DecisionInput
noPosting =
    input {
        inputKind = NonRecognition
        , inputTreatment = P.NoEntry
        , inputOutcome = NoPosting (Just "引渡し時")
        , inputReason = Just why
        }


target :: Maybe JournalTarget
target = Just (JournalTarget (eid 1) J.Regular "仕入" False Nothing [] Nothing)


withEffects
    :: Either [DecisionError] [DecisionEffect] -> ([DecisionEffect] -> Expectation) -> Expectation
withEffects result verify = case result of
    Left errors -> expectationFailure ("command rejected: " <> show errors)
    Right effects -> verify effects


decisionState :: DecisionState -> [DecisionEffect] -> DecisionState
decisionState =
    foldl'
        ( \state change -> case change of DecisionChanged event -> applyEvent state event; DecisionJournal _ -> state
        )
