{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 会計判断（集約の子）。根拠・方針・変更区分・期間別の影響を持つ（設計書 6.9）。
module Domain.Decision.Record
    ( DecisionId
    , DecisionKind (..)
    , Outcome (..)
    , Amends (..)
    , EstimateBasis (..)
    , Calculation (..)
    , DecisionInput (..)
    , PeriodEffect (..)
    , DecisionStatus (..)
    , DecisionReason (..)
    , AccountingDecision (..)
    , decisionId
    , decisionInput
    , decisionReason
    , decisionPolicy
    , decisionBasedOn
    , decisionBasisFacts
    , decisionIsManual
    , decisionOutcome
    , decisionAmount
    , decisionFactIds
    , decisionChange
    , decisionStatus
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book.Account (AccountId, Side (..))
import Domain.Shared.Actor (Actor)
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id
import Domain.Shared.Money (Money (..), RoundingResult, functionalMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Fact qualified as Fact
import Domain.Ledger.Journal qualified as Journal
import Domain.Period.FiscalYear qualified as Year
import Domain.Policy qualified as Policy


type DecisionId = Id 'KDecision


data DecisionKind = Recognition | NonRecognition | Measurement | Classification | Estimate | Settlement
    deriving stock (Data, Eq, Generic, Show)


-- | 生成すべき仕訳明細と訂正の方式（6.17.6）、または認識しないこと。
data Outcome = Postings (NonEmpty Journal.LineInput) (Maybe Amends) | NoPosting (Maybe Text)
    deriving stock (Data, Eq, Generic, Show)


-- | 訂正の方式。対象はグループの根（K1）。
data Amends = AmendsByCorrection Journal.EntryId | AmendsByAdjustment Journal.EntryId
    deriving stock (Data, Eq, Generic, Show)


data EstimateBasis = EstimateBasis {
    estimateName :: Text
    , estimateValue :: Rational
    , estimateUnit :: Text
    , estimateAssumptions :: [Text]
    , estimateEffectiveOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


data Calculation = Calculation {
    calculationMethod :: Text
    , calculationInputs :: [(Text, Rational)]
    , calculationSteps :: [Text]
    , calculationResult :: Money
    , calculationRounding :: Maybe RoundingResult
    }
    deriving stock (Data, Eq, Generic, Show)


data DecisionInput = DecisionInput {
    inputSubjects :: NonEmpty EntityRef
    , inputKind :: DecisionKind
    , inputTreatment :: Policy.Treatment
    , inputOutcome :: Outcome
    , inputReason :: Maybe Reason
    , inputBasisFacts :: [(Text, Text)]
    , inputEstimates :: [EstimateBasis]
    , inputCalculation :: Maybe Calculation
    , inputActor :: Actor
    , inputDecidedOn :: Day
    , inputEffectiveOn :: Day
    , inputManual :: Bool
    , inputChange :: Maybe ChangeCategory
    -- ^ 会計上の変更区分（6.17.3）。改訂・訂正では必須（C1, C2）。利用者が選び、推定しない（C6）
    , inputPeriodEffects :: [PeriodEffect]
    -- ^ 過年度の期間別影響額（6.17.8。修正再表示・遡及適用の根拠）
    , inputImpracticable :: Maybe (Year.FiscalYearId, Reason)
    -- ^ これより前の年度は実務上算定できない（RS3）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 影響を帰属させる過年度と科目、その年度内の増減（借方を正とする）。
data PeriodEffect = PeriodEffect {
    effectYear :: Year.FiscalYearId
    , effectAccount :: AccountId
    , effectAmount :: Money
    , effectCalculation :: Maybe Calculation
    }
    deriving stock (Data, Eq, Generic, Show)


data DecisionStatus = Proposed | Confirmed | Superseded DecisionId Reason | Withdrawn Reason
    deriving stock (Data, Eq, Generic, Show)


{- | 判断の理由。利用者が書いた理由か、適用した方針が定める定型の処理か（設計書 6.7）。
定型の処理の説明の文は記録せず、表示側が方針と処理から言語ごとに作る。
-}
data DecisionReason = StatedReason Reason | PolicyRoutine
    deriving stock (Data, Eq, Generic, Show)


data AccountingDecision = AccountingDecision {
    decisionKey :: DecisionId
    , recordedInput :: DecisionInput
    , appliedPolicy :: Maybe PolicyRef
    , factRevisions :: Map Fact.FactId Integer
    , recordedStatus :: DecisionStatus
    }
    deriving stock (Data, Eq, Generic, Show)


decisionId :: AccountingDecision -> DecisionId
decisionId = (.decisionKey)


decisionInput :: AccountingDecision -> DecisionInput
decisionInput = (.recordedInput)


decisionReason :: AccountingDecision -> DecisionReason
decisionReason = maybe PolicyRoutine StatedReason . inputReason . decisionInput


decisionPolicy :: AccountingDecision -> Maybe PolicyRef
decisionPolicy = (.appliedPolicy)


decisionBasedOn :: AccountingDecision -> Map Fact.FactId Integer
decisionBasedOn = (.factRevisions)


decisionBasisFacts :: AccountingDecision -> [(Text, Text)]
decisionBasisFacts = inputBasisFacts . decisionInput


decisionIsManual :: AccountingDecision -> Bool
decisionIsManual = inputManual . decisionInput


decisionOutcome :: AccountingDecision -> Outcome
decisionOutcome = inputOutcome . decisionInput


-- | 判断が定めた金額：計算の結果。計算がなければ、作る仕訳の借方の合計。仕訳にしない判断は 'Nothing'。
decisionAmount :: AccountingDecision -> Maybe Money
decisionAmount decision =
    case (inputCalculation (decisionInput decision), decisionOutcome decision) of
        (Just calculation, _) -> Just (calculationResult calculation)
        (Nothing, Postings lines' _) -> Just (functionalMoney (Journal.inputTotal Debit lines'))
        (Nothing, NoPosting _) -> Nothing


-- | 判断のもとになった事実（版を記録した事実と、対象に挙げた事実）。
decisionFactIds :: AccountingDecision -> Set (Id 'KFact)
decisionFactIds decision =
    Map.keysSet (decisionBasedOn decision)
        <> Set.fromList [fact | RefFact fact <- toList (inputSubjects (decisionInput decision))]


decisionChange :: AccountingDecision -> Maybe ChangeCategory
decisionChange = inputChange . decisionInput


decisionStatus :: AccountingDecision -> DecisionStatus
decisionStatus = (.recordedStatus)
