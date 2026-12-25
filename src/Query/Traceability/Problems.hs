-- | 由来の完全性の検査
module Query.Traceability.Problems
    ( TraceProblem (..)
    , traceProblems
    )
where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortOn)

import Data.Set qualified as Set

import Query.Traceability.Edge
import Query.Traceability.Node
import Query.Traceability.Projection
import Query.Traceability.Summary


-- 完全性 ---------------------------------------------------------------------

data TraceProblem
    = DanglingReference Edge
    | SelfReference Edge
    | CyclicRelation RelationKind [NodeRef]
    deriving stock (Eq, Show)


{- | 参照先の欠落（FR-TRC-006）と、循環を禁止する関係の自己参照・循環（FR-TRC-007）。
'RelatedTo' は対称関係であり循環の概念を持たない。
-}
traceProblems :: TraceProjection -> [TraceProblem]
traceProblems projection =
    dangling <> selfReferences <> cycles
    where
        edges = projEdges projection
        dangling =
            [ DanglingReference edge
            | edge <- edges
            , missing (edgeFrom edge) || missing (edgeTo edge)
            ]
        missing ref = case nodeSummary projection ref of
            Just summary -> summaryStatus summary == NodeMissing
            Nothing -> True
        selfReferences =
            [ SelfReference edge
            | edge <- edges
            , edgeFrom edge == edgeTo edge
            , edgeRelation edge `elem` acyclicRelations
            ]
        cycles =
            [ CyclicRelation relation (sortOn id nodes)
            | relation <- acyclicRelations
            , let
                relationEdges = [e | e <- edges, edgeRelation e == relation, edgeFrom e /= edgeTo e]
                graph =
                    [ (ref, ref, [edgeTo e | e <- relationEdges, edgeFrom e == ref])
                    | ref <- Set.toList (Set.fromList (concatMap (\e -> [edgeFrom e, edgeTo e]) relationEdges))
                    ]
            , scc <- stronglyConnComp graph
            , nodes <- case scc of
                CyclicSCC ns -> [ns]
                AcyclicSCC _ -> []
            ]
        acyclicRelations = [Reverses, TakesBack, Corrects, Supersedes, DerivedFrom, Allocates, Settles, Modifies]
