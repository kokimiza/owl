-- | 提案中の会計判断の確定（FR-DEC-004）。仕訳を伴う判断は、同じ Tx で仕訳を作る。
module Application.Command.Decision.ConfirmDecision
    ( confirmDecision
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Decision.ConfirmDecision
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveJournalTarget)
import Application.Port.Resolve.Reference (displayDecisionIn, displayEntryIn, resolveDecision)
import Domain.Book (BookCommand (..), BookState, bookDecisions, bookLedger)
import Domain.Decision (DecisionCommand (..), DecisionInput (..), decisionInput, findDecision)


confirmDecision
    :: CommandEnv
    -> BookState
    -> ConfirmDecisionRequest
    -> Either AppError (Committed ConfirmDecisionResponse)
confirmDecision env state request = do
    decision <- requested (resolved (resolveDecision (bookDecisions state) (cdDecision request)))
    target <-
        requested
            ( traverse
                ( \(input, journal) ->
                    resolveJournalTarget state (inputOutcome input) (inputEffectiveOn input) entry spare journal
                )
                ((,) . decisionInput <$> findDecision decision (bookDecisions state) <*> cdJournal request)
            )
    committed <-
        commitCommands
            env
            state
            ( WriteDecision
                ( ConfirmDecision
                    decision
                    target
                )
                :| []
            )
    pure $
        respond committed $ \after ->
            ConfirmDecisionResponse
                (displayDecisionIn (bookDecisions after) decision)
                (displayEntryIn (bookLedger after) entry <$ cdJournal request)
    where
        entry = freshId 1 env
        spare = [freshId n env | n <- [2 ..]]
