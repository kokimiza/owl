-- | 金額の由来
module Query.Traceability.Provenance
    ( Provenance (..)
    , provenance
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Maybe (isJust, listToMaybe, mapMaybe)

import Data.Set qualified as Set

import Query.Traceability.Edge
import Query.Traceability.Gap
import Query.Traceability.Node
import Query.Traceability.Projection
import Query.Traceability.Summary


-- 由来 -----------------------------------------------------------------------

data Provenance = Provenance {
    provenancePath :: [NodeRef]
    , provenanceEdges :: [Edge]
    , provenanceGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 標準の連鎖「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を辿る。
経路が途切れる箇所は 'Gap' として明示する（AC-030）。
-}
provenance :: TraceProjection -> NodeRef -> Provenance
provenance projection root =
    let
        (path, edges) = walk root Set.empty
        gaps =
            nubOrd $
                concatMap summaryGaps (mapMaybe (nodeSummary projection) path)
                    <> [DanglingReferenceGap root | not (isJust (nodeSummary projection root))]
    in
        Provenance path edges gaps
    where
        walk ref seen
            | ref `Set.member` seen = ([], [])
            | otherwise = case nextStep ref of
                Nothing -> ([ref], [])
                Just (edge, next) ->
                    let
                        (restPath, restEdges) = walk next (Set.insert ref seen)
                    in
                        (ref : restPath, edge : restEdges)
        -- 次の一歩：関係の優先順で、有効な関係を先に選ぶ
        nextStep ref =
            listToMaybe
                $ sortOn (\(edge, _) -> (not (edgeActive edge), relationPriority (edgeRelation edge)))
                $ [ (edge, edgeTo edge)
                  | edge <- edgesFrom projection ref
                  , edgeRelation edge
                        `elem` [ ContributesTo
                               , BelongsTo
                               , DerivedFrom
                               , TakesBack
                               , Recognizes
                               , Measures
                               , EvidencedBy
                               , ObservedFrom
                               , AppliesPolicy
                               ]
                  , not (isFigureBelongsTo edge)
                  ]
                    <> [ (edge, edgeFrom edge)
                       | edge <- edgesTo projection ref
                       , edgeRelation edge `elem` [Identifies, ContributesTo]
                       , nodeKindOf ref == FactNode || nodeKindOf ref == FigureNodeKind
                       ]
            where
                isFigureBelongsTo edge =
                    edgeRelation edge == BelongsTo && nodeKindOf (edgeFrom edge) == FigureNodeKind
        relationPriority = \case
            BelongsTo -> 0 :: Int
            DerivedFrom -> 1
            TakesBack -> 1
            Recognizes -> 2
            Measures -> 2
            Identifies -> 3
            EvidencedBy -> 4
            ObservedFrom -> 5
            AppliesPolicy -> 6
            ContributesTo -> 0
            _ -> 9
