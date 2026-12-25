-- | ノードの要約：名前・状態・記録した Tx・不足
module Query.Traceability.Summary
    ( NodeStatus (..)
    , TxRef (..)
    , NodeSummary (..)
    , NodeLabel (..)
    , missingSummary
    , summarize
    , labelled
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (Money (..))
import Domain.Shared.Reason (Reason)
import Query.Traceability.Gap
import Query.Traceability.Node

import Domain.Decision qualified as Decision
import Domain.Policy qualified as Policy


-- | ノードの状態。取消・訂正・取下げは理由とともに残し、消えたように見せない。
data NodeStatus
    = NodeActive
    | NodeDraft
    | NodePosted
    | NodeCancelled Reason
    | NodeSuperseded NodeRef (Maybe Reason)
    | NodeWithdrawn Reason
    | NodeRetracted Reason
    | NodeReopened Reason
    | NodeInactive Reason
    | -- | 参照先が存在しない（FR-TRC-006 の検出結果）
      NodeMissing
    deriving stock (Eq, Show)


-- | 記録した Tx（FR-TRC-005・FR-TRC-010）。Tx の前後関係そのものは会計上の関係にしない。
data TxRef = TxRef {
    txRefId :: Id 'KTx
    , txRefRecordedAt :: UTCTime
    , txRefActor :: Actor
    }
    deriving stock (Eq, Ord, Show)


data NodeSummary = NodeSummary {
    summaryRef :: NodeRef
    , summaryKind :: NodeKind
    , summaryLabel :: NodeLabel
    , summaryAmount :: Maybe Money
    , summaryDate :: Maybe Day
    , summaryStatus :: NodeStatus
    , summaryRecordedIn :: Maybe TxRef
    , summaryGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 節点の名前。摘要などの記録の値はそのまま持ち、判断は種類と処理を値で持つ。
判断の名前の言葉は表示側が言語ごとに決める（設計書 11.7.2）。
-}
data NodeLabel = NamedLabel Text | DecisionLabel Decision.DecisionKind Policy.Treatment
    deriving stock (Eq, Show)


missingSummary :: NodeRef -> NodeSummary
missingSummary ref =
    NodeSummary
        ref
        (nodeKindOf ref)
        (NamedLabel (nodeLabel ref))
        Nothing
        Nothing
        NodeMissing
        Nothing
        [DanglingReferenceGap ref]


summarize :: NodeRef -> Text -> Maybe Money -> Maybe Day -> NodeStatus -> [Gap] -> NodeSummary
summarize ref label = labelled ref (NamedLabel label)


labelled :: NodeRef -> NodeLabel -> Maybe Money -> Maybe Day -> NodeStatus -> [Gap] -> NodeSummary
labelled ref label amount date status gaps =
    NodeSummary ref (nodeKindOf ref) label amount date status Nothing gaps
