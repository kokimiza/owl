-- | 任意の記録の要約・関係・由来
module Query.Explanation.Entity
    ( EntityExplanation (..)
    , explainEntity
    )
where

import Query.Traceability


-- 任意の記録 -----------------------------------------------------------------

data EntityExplanation = EntityExplanation {
    entitySummary :: NodeSummary
    , entityOutgoing :: [Edge]
    , entityIncoming :: [Edge]
    , entityProvenance :: Provenance
    , entityProblems :: [TraceProblem]
    }
    deriving stock (Eq, Show)


-- | 任意の記録の要約・関係・由来（@owl explain <ID>@ の中核）。
explainEntity :: TraceProjection -> NodeRef -> Either TraceError EntityExplanation
explainEntity projection ref =
    case nodeSummary projection ref of
        Nothing -> Left (UnknownNode ref)
        Just summary ->
            Right
                EntityExplanation {
                    entitySummary = summary
                    , entityOutgoing = edgesFrom projection ref
                    , entityIncoming = edgesTo projection ref
                    , entityProvenance = provenance projection ref
                    , entityProblems =
                        [ problem
                        | problem <- traceProblems projection
                        , problemTouches ref problem
                        ]
                    }
    where
        problemTouches target = \case
            DanglingReference edge -> edgeFrom edge == target || edgeTo edge == target
            SelfReference edge -> edgeFrom edge == target
            CyclicRelation _ nodes -> target `elem` nodes
