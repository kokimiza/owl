{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 会計判断の文脈・確定の対象・失敗。
module Domain.Decision.Context
    ( JournalTarget (..)
    , DecisionContext (..)
    , DecisionEffect (..)
    , DecisionError (..)
    , policyFor
    , entriesToReverse
    )
where

import Data.Data (Data)
import Data.Text (Text)
import GHC.Generics (Generic)

import Domain.Book.Account (AccountId)
import Domain.Decision.Record
import Domain.Decision.State
import Domain.Shared.Id
import Domain.Shared.Ref (EntityRef (..))

import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Year
import Domain.Policy qualified as Policy


data JournalTarget = JournalTarget {
    targetEntry :: Journal.EntryId
    , targetKind :: Journal.EntryKind
    , targetDescription :: Text
    , targetPost :: Bool
    , targetPostingKey :: Maybe Journal.PostingKey
    , targetReversals :: [Journal.EntryId]
    -- ^ 訂正で取り消すグループの各仕訳の反対仕訳の識別子（'Journal.correctionGroup' の順）。訂正以外では空
    , targetReversalPlan :: Maybe Journal.ReversalPlan
    -- ^ 期首の取崩しの予定。訂正では元の仕訳の予定を引き継がず、改めて指定する（6.24.4）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 判断を確定すると取り消す仕訳（訂正の対象のグループ、K2）。訂正でなければ空。
entriesToReverse :: Outcome -> Journal.LedgerState -> [Journal.EntryId]
entriesToReverse = \case
    Postings _ (Just (AmendsByCorrection root)) -> Journal.correctionGroup root
    _ -> const []


data DecisionContext = DecisionContext {
    decisionFacts :: Fact.FactState
    , decisionPolicies :: Policy.PolicyState
    , otherSubjectExists :: EntityRef -> Bool
    , decisionPostingContext :: Journal.PostingContext
    , decisionLedger :: Journal.LedgerState
    , isConfirmedErrorAssessment :: Id 'KAssessment -> Bool
    -- ^ 確定した誤謬の評価で、結論が誤謬に当たらないでないもの（C3）
    , decisionYears :: Year.FiscalYearState
    }


data DecisionEffect = DecisionChanged DecisionEvent | DecisionJournal Journal.JournalEvent
    deriving stock (Data, Eq, Generic, Show)


data DecisionError
    = DuplicateDecisionId DecisionId
    | DecisionNotFound DecisionId
    | DecisionNotProposed DecisionId
    | DecisionNotConfirmed DecisionId
    | DecisionPostingError Journal.JournalError
    | DecisionSubjectUnavailable EntityRef
    | ManualDecisionRequired
    | DecisionReasonRequired
    | InvalidDecisionOutcome
    | MissingJournalTarget
    | UnexpectedJournalTarget
    | DecisionBasisChanged
    | ChangeCategoryRequired
    | ErrorAssessmentUnavailable (Id 'KAssessment)
    | PolicyChangeMismatch PolicyRef (Maybe PolicyRef)
    | EstimateChangeOnKind DecisionKind
    | AmendmentRequiresPosting
    | -- | 期間別影響額は誤謬の訂正か方針の変更にだけ付けられる
      PeriodEffectsWithoutRestatement
    | UnknownEffectYear Year.FiscalYearId
    | -- | 判断の効力発生日の年度より前でない
      EffectYearNotPrior Year.FiscalYearId
    | UnknownEffectAccount AccountId
    | -- | RS1
      UnbalancedPeriodEffects Year.FiscalYearId
    | -- | RS2
      PeriodEffectsDisagreeWithPostings AccountId
    | -- | RS3
      EffectBeforeImpracticable Year.FiscalYearId
    deriving stock (Data, Eq, Generic, Show)


policyFor :: DecisionContext -> DecisionInput -> Maybe Policy.PolicyVersion
policyFor context input = Policy.applicablePolicy (inputEffectiveOn input) (decisionPolicies context)
