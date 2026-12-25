{- | 経済的事実の取下げ（FR-EVT-008）。事実は理由付きの状態として残る。
この事実を根拠とする確定済みの判断は、見直しが必要なものとして応答に含める。
-}
module Application.Command.Fact.RetractFact
    ( retractFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.RetractFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Reference (displayDecisionIn, displayFactIn, resolveFact)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookDecisions, bookFacts)
import Domain.Book.DecisionReview (decisionsToReview)
import Domain.Fact (FactCommand (..))


retractFact
    :: CommandEnv -> BookState -> RetractFactRequest -> Either AppError (Committed RetractFactResponse)
retractFact env state request = do
    (fact, reason) <-
        requested
            ( (,)
                <$> resolved (resolveFact (bookFacts state) (rtfFact request))
                <*> resolved (resolveReason "reason" (rtfReason request))
            )
    committed <-
        commitCommands
            env
            state
            (WriteFact (RetractFact (factKnowledge env (rtfKnownOn request)) fact reason) :| [])
    pure $
        respond committed $ \after ->
            RetractFactResponse {
                responseRetractedFact = displayFactIn (bookFacts after) fact
                , responseRetractStaleDecisions =
                    map (displayDecisionIn (bookDecisions after)) (decisionsToReview fact after)
                }
