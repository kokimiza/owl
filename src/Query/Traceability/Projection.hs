-- | Tx 履歴からの射影
module Query.Traceability.Projection
    ( TraceProjection (..)
    , projectionState
    , projectionEdges
    , projectionNodes
    , TraceError (..)
    , projectTrace
    , projectTraceFull
    , projectTraceBy
    , projectTraceState
    , txRefOf
    , buildProjection
    , nodeSummary
    , edgesFrom
    , edgesTo
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book (BookState, Lineage (..), TxHeader (..), emptyBookState, excludedTxs, linearize)
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (Money (..))
import Query.TracePart
import Query.Traceability.Edge
import Query.Traceability.Gap
import Query.Traceability.Groups
import Query.Traceability.Node
import Query.Traceability.Summary

import Domain.Book.State qualified as BookState


-- 射影 -----------------------------------------------------------------------

data TraceProjection = TraceProjection {
    projState :: BookState
    , projEdges :: [Edge]
    , projNodes :: Map NodeRef NodeSummary
    , projTxOrder :: [TxRef]
    , projFromHistory :: Bool
    }
    deriving stock (Eq, Show)


projectionState :: TraceProjection -> BookState
projectionState = projState


projectionEdges :: TraceProjection -> [Edge]
projectionEdges = projEdges


projectionNodes :: TraceProjection -> Map NodeRef NodeSummary
projectionNodes = projNodes


data TraceError
    = UnknownNode NodeRef
    | InvalidGraphQuery Text
    | InvalidHistory Text
    | NotOpenItem LineId
    deriving stock (Eq, Show)


{- | Tx 履歴から射影を構築する。線形化した順に再生し、関係が初めて現れた Tx と
終了した Tx を刻む。解決 Tx で除外された Tx のイベントは適用しない（9.11.7）。
-}
projectTrace :: [(TxHeader, [DomainEvent])] -> Either TraceError TraceProjection
projectTrace = projectTraceBy changesOf


-- | 定義どおり、Tx ごとにすべての関係とノードを作り直す射影。差分で作る 'projectTrace' と同じ結果になることの検証に使う。
projectTraceFull :: [(TxHeader, [DomainEvent])] -> Either TraceError TraceProjection
projectTraceFull = projectTraceBy (\_ _ -> (allParts, everything))


{- | Tx ごとに、その Tx のイベントが変えた状態の部分（@changed@。仕訳は変わった仕訳）を読む関係とノードだけを作り直す。
変わっていないものから導いた関係とノードは前の Tx の後と同じなので、記録はすでにある（件数の二乗にしない。設計書 12.4）。
-}
projectTraceBy
    :: (BookState -> [DomainEvent] -> (Set Part, ItemScope))
    -> [(TxHeader, [DomainEvent])]
    -> Either TraceError TraceProjection
projectTraceBy changed history
    | null history = Right (buildProjection emptyBookState [] True Map.empty Map.empty)
    | otherwise = do
        lineage <- case linearize (map fst history) of
            Left errors -> Left (InvalidHistory (T.pack (show errors)))
            Right lineage -> Right lineage
        let
            eventsOf = Map.fromList [(txId h, es) | (h, es) <- history]
            ordered = lineageOrder lineage
            excludedIds = excludedTxs ordered
            step (state, seenEdges, seenNodes) header =
                let
                    events =
                        if txId header `Set.member` excludedIds
                            then []
                            else Map.findWithDefault [] (txId header) eventsOf
                    state' = BookState.recordTransaction header (foldl' BookState.applyEvent state events)
                    (parts, scope) = changed state' events
                    affected :: Group a -> Bool
                    affected group = not (Set.disjoint (groupParts group) parts)
                    edgesNow = concat [buildGroup scope state' group | group <- edgeGroups, affected group]
                    seenEdges' = foldl' recordEdge seenEdges edgesNow
                    -- 記録済みなら先の記録を正とし、終了したときだけ終了 Tx を刻む（'mergeEdgeRecord'）
                    recordEdge acc edge =
                        Map.insertWith
                            (\new old -> mergeEdgeRecord old new)
                            (edgeKey edge)
                            (edge {edgeRecordedIn = Just (txRefOf header)})
                            acc
                    seenNodes' =
                        foldl'
                            ( \acc ref ->
                                if ref `Map.member` acc
                                    then acc
                                    else Map.insert ref (txRefOf header) acc
                            )
                            seenNodes
                            [summaryRef node | group <- nodeGroups, affected group, node <- buildGroup scope state' group]
                in
                    -- 次の Tx の前に評価しきる（途中の状態を未評価のまま連ねて、すべての Tx の時点の状態を抱えない）
                    state' `seq` seenEdges' `seq` seenNodes' `seq` (state', seenEdges', seenNodes')
            (finalState, edgeRecords, nodeRecords) =
                foldl' step (emptyBookState, Map.empty, Map.empty) ordered
        pure
            ( buildProjection
                finalState
                (map txRefOf ordered)
                True
                edgeRecords
                nodeRecords
            )


-- | 状態だけから構築する。記録 Tx は不明として 'TxUnknown' で示す。
projectTraceState :: BookState -> TraceProjection
projectTraceState state = buildProjection state [] False Map.empty Map.empty


txRefOf :: TxHeader -> TxRef
txRefOf header = TxRef (txId header) (txRecordedAt header) (txActor header)


buildProjection
    :: BookState
    -> [TxRef]
    -> Bool
    -> Map (RelationKind, NodeRef, NodeRef, Maybe Money, Maybe Day) Edge
    -> Map NodeRef TxRef
    -> TraceProjection
buildProjection state txOrder fromHistory edgeRecords nodeRecords =
    TraceProjection
        state
        edges
        nodes
        txOrder
        fromHistory
    where
        -- 関係の同一性（'edgeKey'）ごとにまとめて記録と突き合わせ、その順に並べる
        currentEdges = Map.fromListWith (flip (<>)) [(edgeKey e, [e]) | e <- stateEdges state]
        edges =
            concat . Map.elems $
                Map.mergeWithKey
                    (\_ current recorded -> Just (map (`withRecord` recorded) current))
                    id
                    -- 現在の状態に残っていない関係（下書きの破棄など）も履歴として残す
                    (Map.map (\recorded -> [recorded {edgeActive = False}]))
                    currentEdges
                    edgeRecords
        withRecord e recorded =
            e {
                edgeRecordedIn = edgeRecordedIn recorded
                , edgeEndedIn = edgeEndedIn recorded
                , edgeEndedReason = maybe (edgeEndedReason e) Just (edgeEndedReason recorded)
                }
        baseNodes = stateNodes state
        -- 関係が指すのに状態にないものは、欠けたノードとして示す
        dangling =
            Map.fromList
                [ (ref, missingSummary ref)
                | e <- edges
                , ref <- [edgeFrom e, edgeTo e]
                , ref `Map.notMember` baseNodes
                ]
        nodes = Map.mapWithKey withRecordedIn (Map.union baseNodes dangling)
        withRecordedIn ref summary =
            summary {
                summaryRecordedIn = Map.lookup ref nodeRecords
                , summaryGaps =
                    summaryGaps summary
                        <> [TxUnknown | not fromHistory, summaryStatus summary /= NodeMissing]
                }


nodeSummary :: TraceProjection -> NodeRef -> Maybe NodeSummary
nodeSummary projection ref = Map.lookup ref (projNodes projection)


edgesFrom :: TraceProjection -> NodeRef -> [Edge]
edgesFrom projection ref = [e | e <- projEdges projection, edgeFrom e == ref]


edgesTo :: TraceProjection -> NodeRef -> [Edge]
edgesTo projection ref = [e | e <- projEdges projection, edgeTo e == ref]
