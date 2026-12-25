{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 判断の提案。方針の版と、根拠にした事実の版を留める。
module Domain.Decision.Proposal
    ( validateSubjects
    , proposeDecision
    )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (isJust)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Decision.Change
import Domain.Decision.Context
import Domain.Decision.Record
import Domain.Decision.State
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Validation

import Domain.Fact qualified as Fact
import Domain.Policy qualified as Policy


validateSubjects
    :: DecisionContext -> NonEmpty EntityRef -> Validation [DecisionError] (Map Fact.FactId Integer)
validateSubjects context = fmap (Map.unions . toList) . traverse validate
    where
        validate ref = case ref of
            RefFact i -> case Fact.findFact i (decisionFacts context) of
                Just fact
                    | Fact.factStatus fact == Fact.Confirmed ->
                        ok (Map.singleton i (Fact.revisionNumber (Fact.currentRevision fact)))
                _ -> failure [DecisionSubjectUnavailable ref]
            _ -> Map.empty <$ check (otherSubjectExists context ref) (DecisionSubjectUnavailable ref)


proposeDecision
    :: DecisionContext
    -> DecisionState
    -> DecisionId
    -> DecisionInput
    -> Either [DecisionError] AccountingDecision
proposeDecision context (DecisionState decisions) i input =
    toEither $
        (\basedOn -> AccountingDecision i input ref basedOn Proposed)
            <$> ( check (Map.notMember i decisions) (DuplicateDecisionId i)
                    *> check (isJust policySupports || inputManual input) ManualDecisionRequired
                    *> check validOutcome InvalidDecisionOutcome
                    *> check (isJust (inputReason input) || routine) DecisionReasonRequired
                    *> validateChange context input ref
                    *> validatePeriodEffects context input
                    *> validateSubjects context (inputSubjects input)
                )
    where
        policy = policyFor context input
        ref = Policy.versionRef <$> policy
        treatment = inputTreatment input
        policySupports = do
            version <- policy
            if Set.member treatment (Policy.supportedTreatments (Policy.versionContent version))
                then Just (Policy.versionRef version)
                else Nothing
        nonRecognition = inputKind input == NonRecognition
        validOutcome = case inputOutcome input of
            Postings _ _ -> not nonRecognition && treatment /= Policy.NoEntry
            NoPosting _ -> True
        -- 理由を省けるのは、方針が定める定型の処理だけ。訂正・調整は訂正の仕訳に理由を残すので省けない
        routine = case inputOutcome input of
            Postings _ (Just _) -> False
            _ -> isJust policySupports && not (nonRecognition || inputManual input)
