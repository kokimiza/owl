{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 判断の提案。方針の版と、根拠にした事実の版を留める。
module Domain.Decision.Proposal
    ( validateSubjects
    , proposeDecision
    , receiveProposal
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
            _ -> validateOther context ref


-- | 事実のほかの対象は、版を持たない。あることだけを確かめる。
validateOther
    :: DecisionContext -> EntityRef -> Validation [DecisionError] (Map Fact.FactId Integer)
validateOther context ref =
    Map.empty <$ check (otherSubjectExists context ref) (DecisionSubjectUnavailable ref)


proposeDecision
    :: DecisionContext
    -> DecisionState
    -> DecisionId
    -> DecisionInput
    -> Either [DecisionError] AccountingDecision
proposeDecision context state i input =
    proposeUnder
        context
        state
        i
        input
        (policyFor context input)
        (validateSubjects context (inputSubjects input))


{- | 受け取った提案を、書いた人が見た方針と事実の版で確かめ直す。

並行した方針の採用や事実の訂正・取消は、提案を断る理由にしない。方針の版は、確定するときに今の版と比べる。
-}
receiveProposal
    :: DecisionContext -> DecisionState -> AccountingDecision -> Either [DecisionError] DecisionEvent
receiveProposal context state recorded = do
    policy <- case decisionPolicy recorded of
        Nothing -> Right Nothing
        Just ref -> case Policy.findPolicyVersion ref (decisionPolicies context) of
            Just version | Policy.versionEffectiveFrom version <= inputEffectiveOn input -> Right (Just version)
            _ -> Left [DecisionBasisChanged]
    DecisionProposed <$> proposeUnder context state (decisionId recorded) input policy subjects
    where
        input = decisionInput recorded
        subjects = Map.unions . toList <$> traverse subject (inputSubjects input)
        subject ref = case ref of
            RefFact i
                | Just n <- Map.lookup i (decisionBasedOn recorded)
                , Just fact <- Fact.findFact i (decisionFacts context)
                , Fact.factStatus fact /= Fact.Draft
                , Just _ <- Fact.findRevision i n (decisionFacts context) ->
                    ok (Map.singleton i n)
                | otherwise -> failure [DecisionSubjectUnavailable ref]
            _ -> validateOther context ref


proposeUnder
    :: DecisionContext
    -> DecisionState
    -> DecisionId
    -> DecisionInput
    -> Maybe Policy.PolicyVersion
    -> Validation [DecisionError] (Map Fact.FactId Integer)
    -> Either [DecisionError] AccountingDecision
proposeUnder context (DecisionState decisions) i input policy subjects =
    toEither $
        (\basedOn -> AccountingDecision i input ref basedOn Proposed)
            <$> ( check (Map.notMember i decisions) (DuplicateDecisionId i)
                    *> check (isJust policySupports || inputManual input) ManualDecisionRequired
                    *> check validOutcome InvalidDecisionOutcome
                    *> check (isJust (inputReason input) || routine) DecisionReasonRequired
                    *> validateChange context input ref
                    *> validatePeriodEffects context input
                    *> subjects
                )
    where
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
