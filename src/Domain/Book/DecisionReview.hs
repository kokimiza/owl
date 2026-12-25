-- | 事実の訂正・撤回の後に見直しが必要になる判断（設計書 6.10）。
module Domain.Book.DecisionReview
    ( decisionsToReview
    )
where

import Domain.Assessment (isConfirmedError)
import Domain.Book.State (BookState, bookAssessments, bookDecisions, bookFacts)
import Domain.Decision (DecisionId, staleDecisions, staleFact)
import Domain.Fact (FactId)


-- | この事実を根拠とし、見直しが必要になった確定済みの判断。
decisionsToReview :: FactId -> BookState -> [DecisionId]
decisionsToReview fact state =
    [ decision
    | (decision, reason) <-
        staleDecisions (bookFacts state) (isConfirmedError (bookAssessments state)) (bookDecisions state)
    , staleFact reason == Just fact
    ]
