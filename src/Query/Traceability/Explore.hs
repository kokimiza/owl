-- | 射影の探索
module Query.Traceability.Explore
    ( Direction (..)
    , AsOf (..)
    , GraphQuery (..)
    , defaultGraphQuery
    , TraceTree (..)
    , explore
    , edgeVisibleAt
    , isEffectiveBy
    , passesThrough
    , descendsFigures
    , leavesBy
    , offers
    , displayOrder
    )
where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money)
import Query.Traceability.Edge
import Query.Traceability.Node
import Query.Traceability.Projection
import Query.Traceability.Summary


-- 探索 -----------------------------------------------------------------------

data Direction = Upstream | Downstream | Both
    deriving stock (Bounded, Enum, Eq, Show)


-- | 過去時点（FR-GRP-010）。記録軸と会計日軸を混同しない。
data AsOf
    = Current
    | AccountingDay Day
    | RecordedTx (Id 'KTx)
    | RecordedTime UTCTime
    deriving stock (Eq, Show)


data GraphQuery = GraphQuery {
    graphRoot :: NodeRef
    , graphDirection :: Direction
    , graphDepth :: Int
    , graphRelations :: Maybe (Set RelationKind)
    , graphEntityKinds :: Maybe (Set NodeKind)
    , graphDateRange :: Maybe DateRange
    , graphLimitPerNode :: Int
    , graphAsOf :: AsOf
    }
    deriving stock (Eq, Show)


defaultGraphQuery :: NodeRef -> GraphQuery
defaultGraphQuery root =
    GraphQuery {
        graphRoot = root
        , graphDirection = Both
        , graphDepth = 10
        , graphRelations = Nothing
        , graphEntityKinds = Nothing
        , graphDateRange = Nothing
        , graphLimitPerNode = 50
        , graphAsOf = Current
        }


data TraceTree
    = TraceNode NodeSummary [(Edge, TraceTree)]
    | -- | 既出ノードへの参照（FR-GRP-007。同一の情報を別の情報に見せない）
      SeenAbove NodeRef
    | -- | 省略件数（FR-GRP-009）
      Truncated Int
    deriving stock (Eq, Show)


explore :: GraphQuery -> TraceProjection -> Either TraceError TraceTree
explore query projection
    | graphDepth query < 0 = Left (InvalidGraphQuery "depth must not be negative")
    | graphLimitPerNode query <= 0 = Left (InvalidGraphQuery "limit must be positive")
    | otherwise = case nodeSummary projection (graphRoot query) of
        Nothing -> Left (UnknownNode (graphRoot query))
        Just _ -> Right (fst (walk (graphDepth query) Nothing (graphRoot query) Set.empty))
    where
        visibleEdges = filter (edgeVisibleAt (graphAsOf query) projection) (projEdges projection)
        adjacency = foldl' addEdge Map.empty visibleEdges
            where
                addEdge acc edge =
                    Map.insertWith (<>) (edgeFrom edge) [(edge, edgeTo edge)] $
                        Map.insertWith (<>) (edgeTo edge) [(edge, edgeFrom edge)] acc
        walk depth cameFrom ref seen
            | ref `Set.member` seen = (SeenAbove ref, seen)
            | depth <= 0 || not (passesThrough query ref) = (TraceNode (summaryOf ref) [], Set.insert ref seen)
            | otherwise =
                let
                    seen' = Set.insert ref seen
                    neighbours =
                        sortOn displayOrder $
                            [ (edge, neighbour)
                            | (edge, neighbour) <- Map.findWithDefault [] ref adjacency
                            , Just (edgeKey edge) /= cameFrom
                            , offers query ref (edge, neighbour)
                            ]
                    (shown, omitted) = splitAt (graphLimitPerNode query) neighbours
                    (children, seen'') =
                        foldl'
                            ( \(acc, seenAcc) (edge, neighbour) ->
                                let
                                    (child, seenNext) = walk (depth - 1) (Just (edgeKey edge)) neighbour seenAcc
                                in
                                    (acc <> [(edge, child)], seenNext)
                            )
                            ([], seen')
                            shown
                    edgeOfTruncated = case neighbours of
                        (edge, _) : _ -> edge
                        [] -> mkEdge RelatedTo ref ref
                    truncatedNode = [(edgeOfTruncated, Truncated (length omitted)) | not (null omitted)]
                in
                    (TraceNode (summaryOf ref) (children <> truncatedNode), seen'')
        summaryOf ref = fromMaybe (missingSummary ref) (nodeSummary projection ref)


{- | そのノードから先へ辿るか。多くの記録が共有するマスタ（方針・科目など）は、起点でなければ示すだけで先へ辿らない。
辿ると、同じ方針や科目を使う無関係な記録へ広がる（設計書 6.13・11.2。起点にすれば、使う記録を辿れる）。
-}
passesThrough :: GraphQuery -> NodeRef -> Bool
passesThrough query ref = ref == graphRoot query || nodeKindOf ref `notElem` sharedMasterKinds


{- | 報告書の表示行から、その構成要素（合計された明細・内訳の行）へ下るか。下るのは、表示行を起点にしたときだけ。
仕訳や証憑から来たときに下ると、同じ行に合計されただけの無関係な仕訳へ広がる（設計書 6.13.3）。
-}
descendsFigures :: GraphQuery -> Bool
descendsFigures query = nodeKindOf (graphRoot query) == FigureNodeKind


-- | @ref@ から、この関係を通って先へ進めるか（'descendsFigures'）。
leavesBy :: GraphQuery -> NodeRef -> Edge -> Bool
leavesBy query ref edge =
    edgeFrom edge == ref
        || nodeKindOf ref /= FigureNodeKind
        || descendsFigures query


-- | @ref@ から、この関係で隣のノードへ進んでよいか（通ってよい関係・向き・関係の種類・ノードの種類・日付の範囲）。
offers :: GraphQuery -> NodeRef -> (Edge, NodeRef) -> Bool
offers query ref (edge, neighbour) =
    leavesBy query ref edge
        && traversable
        && maybe True (Set.member (edgeRelation edge)) (graphRelations query)
        && maybe True (Set.member (nodeKindOf neighbour)) (graphEntityKinds query)
        && maybe True (\range -> maybe False (containsDay range) (edgeEffectiveOn edge)) (graphDateRange query)
    where
        traversable = case graphDirection query of
            Both -> True
            Upstream -> edgeFrom edge == ref || edgeRelation edge == RelatedTo
            Downstream -> edgeTo edge == ref || edgeRelation edge == RelatedTo


-- | 隣を示す順。ノードごとの上限は、この順の先頭から数える。
displayOrder :: (Edge, NodeRef) -> (RelationKind, NodeRef, Maybe Money)
displayOrder (edge, neighbour) = (edgeRelation edge, neighbour, edgeAmount edge)


{- | 指定時点に見える関係か。記録軸では指定 Tx までに記録された関係だけを示し、
その時点で終了していなかった関係は有効として扱う（終了 Tx は探索側で伏せるのではなく、
関係自体は残す。現在の取消関係を過去にあったように見せないための判定は記録 Tx で行う）。
会計日軸では適用日が指定日より後の関係を除く。適用日のない関係は除かない。
-}
edgeVisibleAt :: AsOf -> TraceProjection -> Edge -> Bool
edgeVisibleAt asOf projection = case asOf of
    Current -> const True
    AccountingDay day -> isEffectiveBy day
    RecordedTx target -> \edge -> case edgeRecordedIn edge of
        Just recorded -> txPosition (txRefId recorded) <= txPosition target
        Nothing -> False
    RecordedTime cutoff -> maybe False ((<= cutoff) . txRefRecordedAt) . edgeRecordedIn
    where
        -- 関係ごとに Tx の列を探さない（関係の数 × Tx の数にしない）
        positions = Map.fromList [(txRefId ref, i) | (i, ref) <- zip [0 :: Int ..] (projTxOrder projection)]
        txPosition tx = Map.findWithDefault (Map.size positions) tx positions


-- | その日までに適用された関係か。適用日のない関係は除かない。
isEffectiveBy :: Day -> Edge -> Bool
isEffectiveBy day = maybe True (<= day) . edgeEffectiveOn
