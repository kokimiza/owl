-- | 判断・評価・方針の、並べ方を変えて試す記録（FR-EYR-118）。
module JudgementSteps
    ( judgementBook
    , judgementCommands
    , hasConfirmed
    , hasPolicy
    , hasAssessment
    )
where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (fromGregorian)
import Domain.Book
import Domain.Book.Step hiding (Standpoint (..))
import Domain.Event (DomainEvent (..))
import Domain.Management.Tags (emptyLineTags)
import Domain.Shared.Actor (declaredUser)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Money (Currency (..), Money (..), mkPositive)
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Eyrie (CommitId)
import Test.QuickCheck hiding (Positive)

import Domain.Assessment qualified as Assessment
import Domain.Book.Account qualified as Account
import Domain.Decision qualified as Decision
import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy

import LedgerSteps
import Steps


-- | 確定した仕訳と、確定した事実がある帳簿。
judgementBook :: Either String (Judged CommitId)
judgementBook = do
    base <- ledgerBook
    reason <- first show (mkReason "理由一")
    -- 事実の登録はまだ判断できないので、検証せずに反映する
    recorded <-
        first
            show
            ( decide
                ( WriteFact
                    ( Fact.RecordFact
                        (Fact.KnowledgeInput (fromGregorian 2026 11 5) Nothing)
                        (i' 40)
                        Fact.AsConfirmed
                        (Fact.Manual reason)
                        ( Fact.FactContent
                            Fact.Purchase
                            (Fact.FactDates (fromGregorian 2026 11 5) Nothing Nothing Nothing Nothing)
                            "購入"
                            Nothing
                            (Money JPY 1000)
                            []
                            Nothing
                        )
                    )
                )
                (judgedBook base)
            )
    pure base {judgedBook = foldl' applyEvent (judgedBook base) recorded}


-- | 同じ対象に当たりやすいよう、日付・金額・理由の選択肢を少なくする。仕訳と締めも混ぜる。
judgementCommands :: CommitId -> BookState -> Gen [BookCommand]
judgementCommands name state =
    frequency
        [ (4, ledgerCommands name state)
        , (3, one' WriteDecision (Decision.ProposeDecision new <$> content))
        , (4, one' WriteDecision (Decision.ConfirmDecision <$> decision <*> target))
        , (4, one' WriteDecision (Decision.RecordDecision new <$> content <*> target))
        , (2, one' WriteDecision (Decision.WithdrawProposal <$> decision <*> why))
        ,
            ( 3
            , one'
                WriteDecision
                (Decision.SupersedeDecision <$> decision <*> pure new <*> content <*> why <*> target)
            )
        , (3, one' WriteJournal ((`Journal.Post` []) <$> entry))
        ,
            ( 4
            , one'
                AdoptPolicy
                (Policy.AdoptPolicyVersion Policy.defaultPolicyId Policy.defaultPolicyContent <$> date <*> why)
            )
        , (3, one' WriteAssessment (Assessment.ProposeAssessment (fresh name) <$> judged))
        , (3, one' WriteAssessment (Assessment.ConfirmAssessment <$> assessment))
        , (1, one' WriteAssessment (Assessment.WithdrawAssessment <$> assessment <*> why))
        ,
            ( 2
            , one'
                WriteAssessment
                (Assessment.SupersedeAssessment <$> assessment <*> pure (fresh name) <*> judged <*> why)
            )
        ]
    where
        one' wrap = fmap (pure . wrap)
        new = fresh name
        date = elements [fromGregorian 2026 11 20, fromGregorian 2026 12 5, fromGregorian 2027 1 5]
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        decision = elements (new : Decision.allDecisionIds (bookDecisions state))
        assessment =
            elements
                (fresh name : map Assessment.assessmentId (Assessment.allAssessments (bookAssessments state)))
        entry = elements (i' 20 : i' 21 : Journal.findAllEntryIds (bookLedger state))
        target =
            elements
                [ Nothing
                , Just (made (numbered 4 name) False [])
                , Just (made (numbered 4 name) True [])
                , Just (made (numbered 4 name) True [numbered 5 name])
                , -- 同じ仕訳を二台で作る
                  Just (made (i' 50) False [])
                ]
        made i post reversals = Decision.JournalTarget i Journal.Regular "判断の仕訳" post Nothing reversals Nothing
        content = do
            day <- date
            reason <- why
            amount <- elements (mapMaybe positive [300, 1000])
            root <- entry
            amends <-
                frequency
                    [ (3, pure Nothing)
                    , (1, pure (Just (Decision.AmendsByCorrection root)))
                    , (1, pure (Just (Decision.AmendsByAdjustment root)))
                    ]
            let
                line side n = Journal.LineInput (i' n) Nothing side amount Nothing Nothing Nothing Nothing emptyLineTags
                postings = Decision.Postings (line Account.Debit 7 :| [line Account.Credit 9]) amends
            quiet <- frequency [(1, pure True), (3, pure False)]
            pure
                Decision.DecisionInput {
                    Decision.inputSubjects = RefFact (i' 40) :| []
                    , Decision.inputKind = if quiet then Decision.NonRecognition else Decision.Recognition
                    , Decision.inputTreatment = if quiet then Policy.NoEntry else Policy.Expense
                    , Decision.inputOutcome = if quiet then Decision.NoPosting Nothing else postings
                    , Decision.inputReason = Just reason
                    , Decision.inputBasisFacts = []
                    , Decision.inputEstimates = []
                    , Decision.inputCalculation = Nothing
                    , Decision.inputActor = declaredUser "試験"
                    , Decision.inputDecidedOn = day
                    , Decision.inputEffectiveOn = day
                    , Decision.inputManual = True
                    , Decision.inputChange = Just NotAnAccountingChange
                    , Decision.inputPeriodEffects = []
                    , Decision.inputImpracticable = Nothing
                    }
        judged = do
            day <- date
            reason <- why
            subject <- oneof [RefJournal <$> entry, RefDecision <$> decision, pure (RefFact (i' 40))]
            conclusion <- elements [Assessment.CurrentPeriodError, Assessment.NotAnError]
            targets <- assessment
            input <-
                frequency
                    [
                        ( 3
                        , pure
                            ( Assessment.ErrorInput
                                (subject :| [])
                                (Fact.KnowledgeInput day Nothing)
                                (Assessment.Yes reason)
                                (Assessment.Yes reason)
                                (Assessment.Yes reason)
                                conclusion
                            )
                        )
                    , (1, pure (Assessment.MaterialityInput (targets :| []) [] [] [] Assessment.NotMaterial))
                    ]
            pure (Assessment.AssessmentInput input reason [] (declaredUser "試験") day)
        positive n = either (const Nothing) Just (mkPositive (Money JPY n))


hasConfirmed, hasPolicy, hasAssessment :: Map CommitId Written -> Bool
hasConfirmed = wroteAny \case DecisionEvent (Decision.DecisionConfirmed _) -> True; _ -> False
hasPolicy = wroteAny \case PolicyEvent _ -> True; _ -> False
hasAssessment = wroteAny \case AssessmentEvent _ -> True; _ -> False


wroteAny :: (DomainEvent -> Bool) -> Map CommitId Written -> Bool
wroteAny p = any (any p . wrote) . toList
