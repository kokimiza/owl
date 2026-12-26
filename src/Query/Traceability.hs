{- | 説明系読み取りモデル：会計グラフ・由来・不足の明示（設計書 6.13、FR-TRC-*・FR-GRP-*）。

関係はグラフ専用のストアに保存せず、各集約が持つ参照から導出する（6.13.1）。
向きは「派生側（後から生じた情報）→ 由来側（元になった情報）」に統一する。
ただし 'Identifies'（観測情報 → 経済的事実）と 'Clears'（消込 → 両明細）は
設計書 6.13.1 の表の向きのまま持ち、由来の経路（'provenance'）は標準の連鎖
「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を辿る。

答えだけでなく根拠を必ず含む：関係の意味・金額・適用日・理由、記録した Tx、
取消・訂正で終了した Tx と理由。辿れない部分は 'Gap' として明示する（FR-TRC-025）。

記録 Tx は状態（'BookState'）だけからは分からないため、射影は Tx 履歴
（ヘッダとイベント列）から構築する（'projectTrace'）。状態だけから構築した場合は
記録 Tx が不明であること自体を 'TxUnknown' として示す（'projectTraceState'）。
統合 Tx・解決 Tx は会計上の関係として表示せず（FR-GRP-011）、
射影の 'projectionMerges'・'projectionExcluded' に分けて持つ。
-}
module Query.Traceability
    ( -- * ノードと関係
      NodeRef (..)
    , FigureRef (..)
    , RelationKind (..)
    , NodeKind (..)
    , entityNodeKind
    , nodeKindOf
    , NodeStatus (..)
    , TxRef (..)
    , Edge (..)
    , isActiveEdge
    , Gap (..)
    , NodeSummary (..)
    , NodeLabel (..)

      -- * 射影
    , TraceProjection
    , projectionState
    , projectionEdges
    , projectionNodes
    , projectionBreakdowns
    , TraceError (..)
    , projectTrace
    , projectTraceFull
    , projectTraceState

      -- * 差分の射影の宣言（検査のため）
    , Part (..)
    , partsChangedBy
    , edgeGroupsOf
    , nodeGroupsOf
    , nodeSummary
    , originGaps
    , edgesFrom
    , edgesTo

      -- * 探索
    , Direction (..)
    , AsOf (..)
    , GraphQuery (..)
    , defaultGraphQuery
    , TraceTree (..)
    , explore
    , exploreHistory

      -- * 由来と完全性
    , Provenance (..)
    , provenance
    , TraceProblem (..)
    , traceProblems
    )
where

import Query.TracePart
import Query.Traceability.Edge
import Query.Traceability.Explore
import Query.Traceability.Gap
import Query.Traceability.Groups
import Query.Traceability.Nearby
import Query.Traceability.Node
import Query.Traceability.Problems
import Query.Traceability.Projection
import Query.Traceability.Provenance
import Query.Traceability.RecordGaps
import Query.Traceability.Summary

