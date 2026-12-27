{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 根拠が変わって見直しが要る判断。
module Domain.Decision.Staleness
    ( StaleReason (..)
    , staleFact
    , staleDecisions
    , isPolicyReplaced
    )
where

import Data.Data (Data)
import Data.Foldable (toList)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Decision.Record
import Domain.Decision.State
import Domain.Shared.Change (ChangeCategory (..))
import Domain.Shared.Id

import Domain.Fact qualified as Fact
import Domain.Policy qualified as Policy


data StaleReason
    = FactRevisionChanged Fact.FactId Integer Integer
    | DecisionFactRetracted Fact.FactId
    | DecisionFactMissing Fact.FactId
    | ErrorAssessmentNotCurrent (Id 'KAssessment)
    deriving stock (Data, Eq, Generic, Show)


-- | 見直しの理由になった事実。
staleFact :: StaleReason -> Maybe Fact.FactId
staleFact = \case
    FactRevisionChanged fact _ _ -> Just fact
    DecisionFactRetracted fact -> Just fact
    DecisionFactMissing fact -> Just fact
    ErrorAssessmentNotCurrent _ -> Nothing


staleDecisions
    :: Fact.FactState -> (Id 'KAssessment -> Bool) -> DecisionState -> [(DecisionId, StaleReason)]
staleDecisions facts isConfirmedError (DecisionState decisions) =
    [ (decisionId decision, ErrorAssessmentNotCurrent i)
    | decision <- Map.elems decisions
    , decisionStatus decision == Confirmed
    , Just (ErrorCorrection assessments) <- [decisionChange decision]
    , i <- toList assessments
    , not (isConfirmedError i)
    ]
        <> [ (decisionId decision, reason)
           | decision <- Map.elems decisions
           , decisionStatus decision == Confirmed
           , (fact, version) <- Map.toList (decisionBasedOn decision)
           , reason <- case Fact.findFact fact facts of
                Nothing -> [DecisionFactMissing fact]
                Just found -> case Fact.factStatus found of
                    Fact.Retracted _ _ -> [DecisionFactRetracted fact]
                    _ ->
                        let
                            current = Fact.revisionNumber (Fact.currentRevision found)
                        in
                            [FactRevisionChanged fact version current | version /= current]
           ]


{- | 確定した判断の適用日に、判断が従ったものと違う方針の版が適用されるようになったか（設計書 6.6）。
判断を取り消したり直したりはしない。見直すかどうかは利用者が決める。
-}
isPolicyReplaced :: Policy.PolicyState -> AccountingDecision -> Bool
isPolicyReplaced policies decision =
    decisionStatus decision == Confirmed
        && decisionPolicy decision
            /= (Policy.versionRef <$> Policy.applicablePolicy (inputEffectiveOn (decisionInput decision)) policies)
