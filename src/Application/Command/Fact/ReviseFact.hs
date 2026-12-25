{- | 確定済みの経済的事実の改訂（FR-EVT-006）。以前の版は残り、改訂の理由とともに履歴になる。
この事実を根拠とする確定済みの判断は、見直しが必要なものとして応答に含める（FR-COR-010）。
-}
module Application.Command.Fact.ReviseFact
    ( reviseFact
    )
where

import Data.List.NonEmpty (NonEmpty (..))

import Application.Command.Env
import Application.Command.Error
import Application.Command.Run
import Application.Port.Fact.ReviseFact
import Application.Port.Resolve.Error (resolved)
import Application.Port.Resolve.Input (resolveFactContent)
import Application.Port.Resolve.Reference (displayDecisionIn, displayFactIn, resolveFact)
import Application.Port.Resolve.Value (resolveReason)
import Domain.Book (BookCommand (..), BookState, bookDecisions, bookFacts)
import Domain.Book.DecisionReview (decisionsToReview)
import Domain.Fact (FactCommand (..), currentRevision, findFact, revisionNumber)


reviseFact
    :: CommandEnv -> BookState -> ReviseFactRequest -> Either AppError (Committed ReviseFactResponse)
reviseFact env state request = do
    (fact, content, reason) <-
        requested
            ( (,,)
                <$> resolved (resolveFact (bookFacts state) (rvfFact request))
                <*> resolveFactContent state (rvfContent request)
                <*> resolved (resolveReason "reason" (rvfReason request))
            )
    committed <-
        commitCommands
            env
            state
            ( WriteFact
                (ReviseFact (factKnowledge env (rvfKnownOn request)) fact (rvfKind request) content reason)
                :| []
            )
    pure $
        respond committed $ \after ->
            ReviseFactResponse {
                responseRevisedFact = displayFactIn (bookFacts after) fact
                , responseRevision = maybe 0 (revisionNumber . currentRevision) (findFact fact (bookFacts after))
                , responseStaleDecisions =
                    map (displayDecisionIn (bookDecisions after)) (decisionsToReview fact after)
                }
