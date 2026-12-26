-- | 会計グラフの関係
module Query.Traceability.Edge
    ( RelationKind (..)
    , Edge (..)
    , isActiveEdge
    , EdgeKey
    , edgeKey
    , mergeEdgeRecord
    , mkEdge
    )
where

import Data.Time.Calendar (Day)

import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Query.Traceability.Node
import Query.Traceability.Summary


{- | 関係の意味（設計書 6.13.1 の表。'BelongsTo'・'PostsTo'・'AppliesPolicy'・
'DuplicateOf' は明細・科目・方針への到達のために足した導出関係）。
-}
data RelationKind
    = EvidencedBy
    | ObservedFrom
    | Identifies
    | DuplicateOf
    | DerivedFrom
    | Recognizes
    | Measures
    | Settles
    | Returns
    | Refunds
    | RelatedTo
    | Modifies
    | Allocates
    | Clears
    | ReconcilesWith
    | Reverses
    | -- | 見越・繰延の期首の取崩し。誤りを正す取消（'Reverses'）とは別（FR-MGT-004）
      TakesBack
    | Corrects
    | Supersedes
    | ContributesTo
    | AppliesPolicy
    | BelongsTo
    | PostsTo
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data Edge = Edge {
    edgeRelation :: RelationKind
    , edgeFrom :: NodeRef
    , edgeTo :: NodeRef
    , edgeAmount :: Maybe Money
    , edgeEffectiveOn :: Maybe Day
    , edgeReason :: Maybe Reason
    , edgeRecordedIn :: Maybe TxRef
    , edgeEndedIn :: Maybe TxRef
    , edgeEndedReason :: Maybe Reason
    , edgeActive :: Bool
    }
    deriving stock (Eq, Show)


isActiveEdge :: Edge -> Bool
isActiveEdge = edgeActive


-- | 関係の同一性（状態の変化で金額・適用日が変われば別の関係として記録する）。
type EdgeKey = (RelationKind, NodeRef, NodeRef, Maybe Money, Maybe Day)


edgeKey :: Edge -> EdgeKey
edgeKey e = (edgeRelation e, edgeFrom e, edgeTo e, edgeAmount e, edgeEffectiveOn e)


{- | 先に記録された関係を正とし、後から終了したら終了 Tx を刻む。
終了した関係が再び有効になることはない（訂正は新しい記録で行う）。
-}
mergeEdgeRecord :: Edge -> Edge -> Edge
mergeEdgeRecord old new
    | edgeActive old && not (edgeActive new) =
        old {
            edgeActive = False
            , edgeEndedIn = edgeRecordedIn new
            , edgeEndedReason = edgeEndedReason new
            }
    | otherwise = old


-- 関係の導出 -----------------------------------------------------------------

mkEdge :: RelationKind -> NodeRef -> NodeRef -> Edge
mkEdge relation from to = Edge relation from to Nothing Nothing Nothing Nothing Nothing Nothing True
