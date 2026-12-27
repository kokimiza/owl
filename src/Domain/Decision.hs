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
    , withoutSupersessions
    , allDecisions
    , allDecisionIds
    , StaleReason (..)
    , staleDecisions
    , staleFact
    , DecisionContext (..)
    , DecisionCommand (..)
    , DecisionEvent (..)
    , DecisionEffect (..)
    , DecisionError (..)
    , decide
    , receiveProposal
    , validateSupersession
    , applyEvent
    )
where

import Control.Monad (unless)
import Data.Data (Data)
import Data.Maybe (fromMaybe, isJust)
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
        validateReplaced old input state
        effects <-
            recordDecision new (input {inputReason = Just (fromMaybe reason input.inputReason)}) target
        pure (effects <> [DecisionChanged (DecisionSuperseded old new reason)])
    where
        findWithStatus expected wrongStatus i = requireStatus expected wrongStatus i state
        recordDecision i input target = do
            proposal <- proposeDecision context state i input
            confirmed <- confirmDecision context proposal target
            pure (DecisionChanged (DecisionProposed proposal) : confirmed)


requireStatus
    :: DecisionStatus
    -> (DecisionId -> DecisionError)
    -> DecisionId
    -> DecisionState
    -> Either [DecisionError] AccountingDecision
requireStatus expected wrongStatus i state = case findDecision i state of
    Nothing -> Left [DecisionNotFound i]
    Just existing
        | decisionStatus existing == expected -> Right existing
        | otherwise -> Left [wrongStatus i]


-- | 確定した判断を、その内容の新しい判断に差し替えられるか。
validateReplaced :: DecisionId -> DecisionInput -> DecisionState -> Either [DecisionError] ()
validateReplaced old input state = do
    previous <- requireStatus Confirmed DecisionNotConfirmed old state
    toEither (validateRevision (inputKind (decisionInput previous)) (inputChange input))


-- | 確定した二つの判断の一方を、もう一方で差し替えられるか。差し替える判断には理由が要る。
validateSupersession :: DecisionId -> DecisionId -> DecisionState -> Either [DecisionError] ()
validateSupersession old new state = do
    replacement <- decisionInput <$> requireStatus Confirmed DecisionNotConfirmed new state
    validateReplaced old replacement state
    unless (isJust (inputReason replacement)) (Left [DecisionReasonRequired])
