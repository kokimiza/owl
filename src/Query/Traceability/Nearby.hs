{- | 1 件の照会：たどって届く記録の分だけから作る探索（設計書 6.13.6）

全体の射影（'projectTrace'）は、すべての関係とノードに記録した Tx を刻む。1 件の照会は、届く記録を先に見つけ、
その分だけを刻む。関係を作る式と探索は同じものを使うので、結果は全体の射影からの探索と等しい。
-}
module Query.Traceability.Nearby
    ( exploreHistory
    )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, TxHeader)
import Domain.Event (DomainEvent)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Ref (EntityRef (..))
import Query.ReportBreakdowns
import Query.TracePart
import Query.TracePart.Scope
import Query.Traceability.Edge
import Query.Traceability.Explore
import Query.Traceability.Groups
import Query.Traceability.Node
import Query.Traceability.Projection


{- | 履歴 @history@ と、それを再生した状態 @state@ からの探索。

記録軸の時点は、刻んだ後でないと見える関係が決まらない。共有するマスタからは、帳簿の大部分へ届く。どちらも全体から作る。
-}
exploreHistory
    :: BookState -> [(TxHeader, [DomainEvent])] -> GraphQuery -> Either TraceError TraceTree
exploreHistory state history query
    | narrows =
        nearbyProjection (alongside (reportBreakdowns history)) state history query Map.empty
            >>= explore query
    | otherwise = projectTrace history >>= explore query
    where
        narrows =
            nodeKindOf (graphRoot query) `notElem` sharedMasterKinds && case graphAsOf query of
                Current -> True
                AccountingDay _ -> True
                RecordedTx _ -> False
                RecordedTime _ -> False


{- | 起点から届く範囲だけの射影。範囲の外の関係とノードは、省いた件数を数えるための関係のほかは含まない。

@known@ は、現在の状態から消えた関係。初めは知らずにたどり、再生して見つけたものが範囲に触れるときだけ、それも通って
たどり直す。たどり直すときは、履歴も初めから再生する（再生の結果を残すと、すべての Tx の時点の状態を抱える。12.4）。
-}
nearbyProjection
    :: ReportBreakdowns
    -> BookState
    -> [(TxHeader, [DomainEvent])]
    -> GraphQuery
    -> Map EdgeKey Edge
    -> Either TraceError TraceProjection
nearbyProjection breakdowns state history query known = do
    (records, lost) <-
        foldl' (recordNearby (`Set.member` reached) (recordingScope reached)) (emptyRecords, Map.empty)
            <$> replaySteps changesOf breakdowns history
    if Map.null known && any (touches (nearbyExpanded nearby)) lost
        then nearbyProjection breakdowns state history query lost
        else pure (projectionOf records)
    where
        nearby = findNearby breakdowns state query known
        reached = nearbyReached nearby
        projectionOf records =
            projectionFrom
                breakdowns
                state
                (nearbyEdges nearby)
                (stateNodesWithin (scopeOf reached) (`Set.member` reached) state)
                []
                True
                (recordedEdges records)
                (recordedNodes records)


-- 届く範囲 --------------------------------------------------------------------

-- | 起点から届く範囲。示しうるノード（'nearbyReached'）と、そのうち先へたどるノード（'nearbyExpanded'）。
data Nearby = Nearby {
    nearbyReached :: !(Set NodeRef)
    , nearbyExpanded :: !(Set NodeRef)
    , nearbyEdges :: [Edge]
    -- ^ 先へたどるノードにつながる、すべての関係（上限で省くものも、件数のために残す）
    }


{- | 起点から一段ずつ、すべての関係を流し読みし、今の段のノードにつながるものだけを残す。関係の索引は作らない
（索引を作る時間は、数段の流し読みより長い。設計書 12.4）。@lost@ は、現在の状態から消えた関係。
-}
findNearby :: ReportBreakdowns -> BookState -> GraphQuery -> Map EdgeKey Edge -> Nearby
findNearby breakdowns state query lost = go (max 1 (graphDepth query)) (Nearby root Set.empty []) root
    where
        -- 参照だけがあって実体のない起点は、関係から分かる。深さが 0 でも一段は読む
        root = Set.singleton (graphRoot query)
        select = selectStateEdges breakdowns state
        go depth nearby arrived
            | depth <= 0 || Set.null frontier = nearby
            | otherwise =
                go
                    (depth - 1)
                    ( Nearby
                        (nearbyReached nearby <> next)
                        (nearbyExpanded nearby <> frontier)
                        (nearbyEdges nearby <> found)
                    )
                    (next `Set.difference` nearbyReached nearby)
            where
                frontier = Set.filter (passesThrough query) arrived
                -- 表示行の構成要素へ下らないなら、寄与は段の明細の分だけでよい
                contributors
                    | descendsFigures query = Nothing
                    | otherwise = Just (linesIn frontier)
                -- 前の段から通れる関係は、もう残してある
                isNew edge = leaves frontier edge && not (leaves (nearbyExpanded nearby) edge)
                leaves refs edge =
                    any (\ref -> ref `Set.member` refs && leavesBy query ref edge) [edgeFrom edge, edgeTo edge]
                current = select frontier contributors isNew
                currentKeys = Set.fromList (map edgeKey current)
                found =
                    current
                        <> [ edge {edgeActive = False}
                           | edge <- Map.elems lost
                           , isNew edge
                           , edgeKey edge `Set.notMember` currentKeys
                           ]
                next = Set.fromList (concat (Map.elems (Map.mapWithKey shownFrom (adjacencyWithin frontier found))))
        {- 探索が示しうる隣。探索は来た関係を除いてから上限まで数えるので、一つ多く採る。同じ関係が二つあると、
        除くときは両方なくなるので、同一性ごとに一つと数える -}
        shownFrom ref =
            map snd
                . take (graphLimitPerNode query + 1)
                . nubOrdOn (edgeKey . fst)
                . sortOn displayOrder
                . filter (\step -> visible (fst step) && offers query ref step)
        visible = case graphAsOf query of
            AccountingDay day -> isEffectiveBy day
            _ -> const True


linesIn :: Set NodeRef -> Set LineId
linesIn refs = Set.fromList [line | EntityNode (RefLine line) <- Set.toList refs]


touches :: Set NodeRef -> Edge -> Bool
touches refs edge = edgeFrom edge `Set.member` refs || edgeTo edge `Set.member` refs


-- | @refs@ のノードごとの、関係と隣のノード。
adjacencyWithin :: Set NodeRef -> [Edge] -> Map NodeRef [(Edge, NodeRef)]
adjacencyWithin refs edges =
    Map.fromListWith
        (<>)
        [ (ref, [(edge, neighbour)])
        | edge <- edges
        , (ref, neighbour) <- [(edgeFrom edge, edgeTo edge), (edgeTo edge, edgeFrom edge)]
        , ref `Set.member` refs
        ]


-- 刻む ------------------------------------------------------------------------

{- | 届く範囲の関係とノードに Tx を刻み、その Tx で消えた関係（下書きの編集・破棄、照合の組の解除など）を拾う。
消えた関係は、範囲によらずすべて拾う（範囲を広げるかを、後で決める）。
-}
recordNearby
    :: (NodeRef -> Bool) -> ItemScope -> (Records, Map EdgeKey Edge) -> Step -> (Records, Map EdgeKey Edge)
recordNearby kept scope (records, lost) step = records' `seq` lost' `seq` (records', lost')
    where
        records' = recordStep kept records step {stepScope = stepScope step `narrowedTo` scope}
        lost' = case stepEdges stepBefore step of
            [] -> lost
            before -> foldl' (\acc edge -> Map.insert (edgeKey edge) edge acc) lost (filter isGone before)
        remaining = Set.fromList (map edgeKey (stepEdges stepAfter step))
        isGone edge = edgeKey edge `Set.notMember` remaining


{- | 刻むために読む記録の範囲：届いた仕訳と判断、寄与を見る明細。仕訳と判断の関係は、どれもその記録か明細を端に持ち、
寄与はどれも明細を端に持つので、届いていない記録の関係は刻まない。ほかの記録（関連付け・照合の組など）の関係は、端からは持ち主が分からないので絞らない。
-}
recordingScope :: Set NodeRef -> ItemScope
recordingScope reached =
    everything {
        scopeEntries = scopeEntries scope
        , scopeDecisions = scopeDecisions scope
        , scopeContributors = scopeContributors scope
        }
    where
        scope = scopeOf reached


{- | 届いたノードの要約に要る記録の範囲。差し替えの先のまだ登録されていない証憑は、差し替えた証憑から分かるので、
証憑は絞らない。
-}
scopeOf :: Set NodeRef -> ItemScope
scopeOf reached =
    ItemScope {
        scopeEntries = only \case
            RefJournal i -> Just i
            RefLine (LineId i _) -> Just i
            _ -> Nothing
        , scopeFacts = only \case RefFact i -> Just i; _ -> Nothing
        , scopeFactLinks = Just Set.empty
        , scopeDecisions = only \case RefDecision i -> Just i; _ -> Nothing
        , scopeReconciliations = Nothing
        , scopeEvidence = Nothing
        , scopeEvidenceLinks = Just Set.empty
        , scopeImports = only \case RefImport i -> Just i; _ -> Nothing
        , scopeObservations = only \case RefObservation i -> Just i; _ -> Nothing
        , scopePolicies = only \case RefPolicy i -> Just i; _ -> Nothing
        , scopeClearings = only \case RefClearing i -> Just i; _ -> Nothing
        , scopeReports = Just (Set.fromList (concatMap reportsOf (Set.toList reached)))
        , scopeResources = only \case RefResource i -> Just i; _ -> Nothing
        , scopeContributors = Just (linesIn reached)
        }
    where
        only :: Ord k => (EntityRef -> Maybe k) -> Maybe (Set k)
        only select = Just (Set.fromList [i | EntityNode ref <- Set.toList reached, Just i <- [select ref]])
        reportsOf = \case
            FigureNode figure -> [figureRefReport figure]
            EntityNode (RefReport i) -> [i]
            _ -> []
