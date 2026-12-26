-- | Tx 履歴からの射影
module Query.Traceability.Projection
    ( TraceProjection (..)
    , projectionState
    , projectionEdges
    , projectionNodes
    , projectionBreakdowns
    , TraceError (..)
    , projectTrace
    , projectTraceFull
    , projectTraceBy
    , projectTraceState
    , txRefOf
    , buildProjection
    , projectionFrom

      -- * 履歴の再生
    , Step (..)
    , replaySteps
    , stepEdges
    , Records (..)
    , emptyRecords
    , recordStep
    , nodeSummary
    , edgesFrom
    , edgesTo
    )
where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book
    ( BookState
    , Lineage (..)
    , TxHeader (..)
    , emptyBookState
    , excludedTxs
    , linearize
    , recordExcludedTransaction
    )
import Domain.Event (DomainEvent (..))
import Domain.Shared.Id (LineId (..))
import Query.History (isChain)
import Query.ReportBreakdowns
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
    , projBreakdowns :: ReportBreakdowns
    -- ^ 報告書の寄与明細（6.12.5）
    }
    deriving stock (Eq, Show)


projectionState :: TraceProjection -> BookState
projectionState = projState


projectionEdges :: TraceProjection -> [Edge]
projectionEdges = projEdges


projectionBreakdowns :: TraceProjection -> ReportBreakdowns
projectionBreakdowns = projBreakdowns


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
projectTraceBy changed history = do
    steps <- replaySteps changed breakdowns history
    let
        -- 一度だけたどり、要る値だけを取り出して残す（どちらを欠いても、すべての Tx の時点の状態を抱える）
        (final, txs, records) = foldl' recorded (emptyBookState, [], emptyRecords) steps
    pure
        (buildProjection breakdowns final (reverse txs) True (recordedEdges records) (recordedNodes records))
    where
        breakdowns = alongside (reportBreakdowns history)
        recorded (_, txs, records) step@Step {stepTx = tx, stepAfter = after} =
            let
                !records' = recordStep (const True) records step
            in
                (after, tx : txs, records')


-- | 履歴の Tx 一つの再生：前後の状態と、変えた部分・範囲。
data Step = Step {
    stepTx :: !TxRef
    , stepBefore :: !BookState
    , stepAfter :: !BookState
    , stepParts :: !(Set Part)
    , stepScope :: !ItemScope
    , stepBreakdowns :: ReportBreakdowns
    -- ^ 履歴のすべての報告書の寄与明細
    }


{- | 線形化した順に再生する。並びは、使う分だけ順に作る（先頭から使って手放せば、途中の状態を抱えない）。
解決 Tx で除外された Tx は、権限を取り上げる変更だけを適用する（9.11.7。関係には現れない）。
-}
replaySteps
    :: (BookState -> [DomainEvent] -> (Set Part, ItemScope))
    -> ReportBreakdowns
    -> [(TxHeader, [DomainEvent])]
    -> Either TraceError [Step]
replaySteps changed breakdowns history = go emptyBookState <$> replayOrder history
    where
        go _ [] = []
        go state (Replayed header events isExcluded : rest) =
            let
                !after
                    | isExcluded = recordExcludedTransaction header events state
                    | otherwise = BookState.recordTransaction header (foldl' BookState.applyEvent state events)
                (parts, scope) = changed after (if isExcluded then [] else events)
            in
                Step (txRefOf header) state after parts scope breakdowns : go after rest


-- | 再生する Tx と、解決 Tx で除外されたか。
data Replayed = Replayed TxHeader [DomainEvent] Bool


-- | 再生する順の Tx。
replayOrder :: [(TxHeader, [DomainEvent])] -> Either TraceError [Replayed]
replayOrder history
    | isChain headers = Right [Replayed header events False | (header, events) <- history]
    | otherwise = do
        lineage <- first (InvalidHistory . T.pack . show) (linearize headers)
        let
            eventsOf = Map.fromList [(txId h, es) | (h, es) <- history]
            ordered = lineageOrder lineage
            excludedIds = excludedTxs ordered
        pure
            [ Replayed
                header
                (Map.findWithDefault [] (txId header) eventsOf)
                (txId header `Set.member` excludedIds)
            | header <- ordered
            ]
    where
        headers = map fst history


-- | その Tx が変えた範囲の関係。@at@ は 'stepBefore' か 'stepAfter'。
stepEdges :: (Step -> BookState) -> Step -> [Edge]
stepEdges at step =
    concat
        [ buildGroup (stepScope step) (at step) group
        | group <- edgeGroups (stepBreakdowns step)
        , affected step group
        ]


affected :: Step -> Group a -> Bool
affected step group = not (Set.disjoint (groupParts group) (stepParts step))


-- | 関係とノードを初めて記録した Tx（と、関係を終了した Tx）。
data Records = Records {
    recordedEdges :: !(Map EdgeKey Edge)
    , recordedNodes :: !(Map NodeRef TxRef)
    }


emptyRecords :: Records
emptyRecords = Records Map.empty Map.empty


{- | Tx が変えた範囲の関係とノードに、その Tx を刻む。刻むのは、@kept@ のノードと、両端が @kept@ の関係だけ。
次の Tx の前に評価しきる（途中の状態を未評価のまま連ねて、すべての Tx の時点の状態を抱えない）。
-}
recordStep :: (NodeRef -> Bool) -> Records -> Step -> Records
-- 刻む Tx は取り出して持つ（@stepTx step@ のまま関係に残すと、その Tx の前後の状態を抱える）
recordStep kept (Records seenEdges seenNodes) step@Step {stepTx = tx} =
    Records
        ( foldl'
            recordEdge
            seenEdges
            [edge | edge <- stepEdges stepAfter step, kept (edgeFrom edge), kept (edgeTo edge)]
        )
        ( foldl'
            recordNode
            seenNodes
            [ summaryRef node
            | group <- nodeGroups
            , affected step group
            , node <- buildGroup (stepScope step) (stepAfter step) group
            , kept (summaryRef node)
            ]
        )
    where
        -- 記録済みなら先の記録を正とし、終了したときだけ終了 Tx を刻む（'mergeEdgeRecord'）
        recordEdge acc edge =
            Map.insertWith
                (\new old -> mergeEdgeRecord old new)
                (edgeKey edge)
                (edge {edgeRecordedIn = Just tx})
                acc
        recordNode acc ref
            | ref `Map.member` acc = acc
            | otherwise = Map.insert ref tx acc


-- | 状態だけから構築する。記録 Tx は不明として 'TxUnknown' で示す。
projectTraceState :: BookState -> TraceProjection
projectTraceState state = buildProjection noBreakdowns state [] False Map.empty Map.empty


txRefOf :: TxHeader -> TxRef
txRefOf header = TxRef (txId header) (txRecordedAt header) (txActor header)


buildProjection
    :: ReportBreakdowns
    -> BookState
    -> [TxRef]
    -> Bool
    -> Map EdgeKey Edge
    -> Map NodeRef TxRef
    -> TraceProjection
buildProjection breakdowns state = projectionFrom breakdowns state (stateEdges breakdowns state) (stateNodes state)


-- | 状態の関係 @current@ とノードの要約 @baseNodes@ に、記録した Tx を突き合わせる。
projectionFrom
    :: ReportBreakdowns
    -> BookState
    -> [Edge]
    -> Map NodeRef NodeSummary
    -> [TxRef]
    -> Bool
    -> Map EdgeKey Edge
    -> Map NodeRef TxRef
    -> TraceProjection
projectionFrom breakdowns state current baseNodes txOrder fromHistory edgeRecords nodeRecords =
    TraceProjection
        state
        edges
        nodes
        txOrder
        fromHistory
        breakdowns
    where
        -- 関係の同一性（'edgeKey'）ごとにまとめて記録と突き合わせ、その順に並べる
        currentEdges = Map.fromListWith (flip (<>)) [(edgeKey e, [e]) | e <- current]
        edges =
            concat . Map.elems $
                Map.mergeWithKey
                    (\_ es recorded -> Just (map (`withRecord` recorded) es))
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
