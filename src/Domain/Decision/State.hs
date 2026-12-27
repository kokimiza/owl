{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 会計判断の集約の状態・イベントと、その中の検索。
module Domain.Decision.State
    ( DecisionState (..)
    , emptyDecisionState
    , findDecision
    , allDecisions
    , allDecisionIds
    , confirmedDecisionsForFact
    , withoutSupersessions
    , DecisionEvent (..)
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Map.Strict (Map)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Decision.Record
import Domain.Shared.Reason (Reason)

import Domain.Fact qualified as Fact


newtype DecisionState = DecisionState (Map DecisionId AccountingDecision)
    deriving stock (Data, Eq, Generic, Show)


emptyDecisionState :: DecisionState
emptyDecisionState = DecisionState Map.empty


findDecision :: DecisionId -> DecisionState -> Maybe AccountingDecision
findDecision i (DecisionState decisions) = Map.lookup i decisions


allDecisions :: DecisionState -> [AccountingDecision]
allDecisions (DecisionState decisions) = Map.elems decisions


-- | 会計判断の識別子（判断の中身をたどらない）。
allDecisionIds :: DecisionState -> [DecisionId]
allDecisionIds (DecisionState decisions) = Map.keys decisions


confirmedDecisionsForFact :: Fact.FactId -> DecisionState -> Set.Set DecisionId
confirmedDecisionsForFact fact = Set.fromList . map decisionId . filter recognizes . allDecisions
    where
        recognizes decision =
            Map.member fact (decisionBasedOn decision)
                && case decision.recordedStatus of
                    (Confirmed; Superseded {}) -> True
                    _ -> False


{- | その判断が差し替えられていないものとして見た状態。

並行した差し替えを知らない人が見た判断を、求め直すのに使う。
-}
withoutSupersessions :: (DecisionId -> Bool) -> DecisionState -> DecisionState
withoutSupersessions unknown (DecisionState decisions) = DecisionState (Map.mapWithKey seen decisions)
    where
        seen i decision = case decision.recordedStatus of
            Superseded _ _ | unknown i -> decision {recordedStatus = Confirmed}
            _ -> decision


data DecisionEvent
    = DecisionProposed AccountingDecision
    | DecisionConfirmed DecisionId
    | DecisionProposalWithdrawn DecisionId Reason
    | DecisionSuperseded DecisionId DecisionId Reason
    deriving stock (Data, Eq, Generic, Show)


applyEvent :: DecisionState -> DecisionEvent -> DecisionState
applyEvent (DecisionState decisions) event = DecisionState $ case event of
    DecisionProposed decision -> Map.insert (decisionId decision) decision decisions
    DecisionConfirmed i -> Map.adjust (setStatus Confirmed) i decisions
    DecisionProposalWithdrawn i reason -> Map.adjust (setStatus (Withdrawn reason)) i decisions
    DecisionSuperseded old new reason -> Map.adjust (setStatus (Superseded new reason)) old decisions
    where
        setStatus status decision = decision {recordedStatus = status}
