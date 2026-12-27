{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | 会計判断。確定時に仕訳下書きと同じトランザクションのイベントを決定する（設計書 6.7）。
module Domain.Decision
    ( DecisionId
    , DecisionKind (..)
    , Outcome (..)
    , Amends (..)
    , EstimateBasis (..)
    , Calculation (..)
    , PeriodEffect (..)
    , DecisionInput (..)
    , JournalTarget (..)
    , entriesToReverse
    , DecisionStatus (..)
    , DecisionReason (..)
    , AccountingDecision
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
    , DecisionState
    , emptyDecisionState
    , findDecision
    , confirmedDecisionsForFact
    , allDecisions
    , allDecisionIds
    , StaleReason (..)
    , staleDecisions
    , staleFact
    , isPolicyReplaced
    , DecisionContext (..)
    , DecisionCommand (..)
    , DecisionEvent (..)
    , DecisionEffect (..)
    , DecisionError (..)
    , decide
    , applyEvent
    )
where

import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)

import Domain.Decision.Change
import Domain.Decision.Confirmation
import Domain.Decision.Context
import Domain.Decision.Proposal
import Domain.Decision.Record
import Domain.Decision.Staleness
import Domain.Decision.State
import Domain.Shared.Reason (Reason)
import Domain.Shared.Validation


data DecisionCommand
    = ProposeDecision DecisionId DecisionInput
    | ConfirmDecision DecisionId (Maybe JournalTarget)
    | RecordDecision DecisionId DecisionInput (Maybe JournalTarget)
    | WithdrawProposal DecisionId Reason
    | SupersedeDecision DecisionId DecisionId DecisionInput Reason (Maybe JournalTarget)
    deriving stock (Data, Eq, Generic, Show)


decide
    :: DecisionContext -> DecisionCommand -> DecisionState -> Either [DecisionError] [DecisionEffect]
decide context command state = case command of
    ProposeDecision i input -> do
        proposal <- proposeDecision context state i input
        pure [DecisionChanged (DecisionProposed proposal)]
    ConfirmDecision i target -> do
        decision <- findWithStatus Proposed DecisionNotProposed i
        confirmDecision context decision target
    RecordDecision i input target -> recordDecision i input target
    WithdrawProposal i reason ->
        [DecisionChanged (DecisionProposalWithdrawn i reason)]
            <$ findWithStatus Proposed DecisionNotProposed i
    SupersedeDecision old new input reason target -> do
        previous <- findWithStatus Confirmed DecisionNotConfirmed old
        toEither (validateRevision (inputKind (decisionInput previous)) (inputChange input))
        effects <-
            recordDecision new (input {inputReason = Just (fromMaybe reason input.inputReason)}) target
        pure (effects <> [DecisionChanged (DecisionSuperseded old new reason)])
    where
        findWithStatus expected wrongStatus i = case findDecision i state of
            Nothing -> Left [DecisionNotFound i]
            Just existing
                | decisionStatus existing == expected -> Right existing
                | otherwise -> Left [wrongStatus i]
        recordDecision i input target = do
            proposal <- proposeDecision context state i input
            confirmed <- confirmDecision context proposal target
            pure (DecisionChanged (DecisionProposed proposal) : confirmed)
