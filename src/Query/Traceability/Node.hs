-- | 会計グラフのノードの参照と種類
module Query.Traceability.Node
    ( FigureRef (..)
    , NodeRef (..)
    , NodeKind (..)
    , entityNodeKind
    , nodeKindOf
    , sharedMasterKinds
    , nodeLabel
    , entity
    )
where

import Data.Text (Text)

import Domain.Shared.Id (displayId)
import Domain.Shared.Ref (EntityRef (..), displayRef)

import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Reporting qualified as Report


-- ノードと関係 ---------------------------------------------------------------

-- | 確定報告の表示行の参照（FR-TRC-020 の追跡の起点）。
data FigureRef = FigureRef {
    figureRefReport :: Report.ReportId
    , figureRefKey :: Text
    }
    deriving stock (Eq, Ord, Show)


data NodeRef
    = EntityNode EntityRef
    | FigureNode FigureRef
    | -- | 仕訳辞書（FR-MST-005）。証憑や判断の対象にはならないので、記録の参照（'EntityRef'）にはしない
      TemplateNodeRef JournalTemplate.JournalTemplateId
    deriving stock (Eq, Ord, Show)


data NodeKind
    = EvidenceNode
    | ObservationNode
    | FactNode
    | PolicyNode
    | AssessmentNode
    | DecisionNode
    | JournalNode
    | LineNode
    | ClearingNode
    | ReconciliationNode
    | ResourceNode
    | ImportNode
    | AccountNode
    | CloseNode
    | ReportNode
    | FigureNodeKind
    | OfficeNode
    | CounterpartyNode
    | ContractNode
    | SubaccountNode
    | TemplateNode
    deriving stock (Bounded, Enum, Eq, Ord, Show)


entityNodeKind :: EntityRef -> NodeKind
entityNodeKind = \case
    RefEvidence _ -> EvidenceNode
    RefObservation _ -> ObservationNode
    RefFact _ -> FactNode
    RefPolicy _ -> PolicyNode
    RefAssessment _ -> AssessmentNode
    RefDecision _ -> DecisionNode
    RefJournal _ -> JournalNode
    RefLine _ -> LineNode
    RefClearing _ -> ClearingNode
    RefReconciliation _ -> ReconciliationNode
    RefResource _ -> ResourceNode
    RefImport _ -> ImportNode
    RefAccount _ -> AccountNode
    RefClose _ -> CloseNode
    RefReport _ -> ReportNode
    RefOffice _ -> OfficeNode
    RefCounterparty _ -> CounterpartyNode
    RefSubaccount _ -> SubaccountNode
    RefContract _ -> ContractNode


nodeKindOf :: NodeRef -> NodeKind
nodeKindOf = \case
    EntityNode ref -> entityNodeKind ref
    FigureNode _ -> FigureNodeKind
    TemplateNodeRef _ -> TemplateNode


-- | 多くの記録が共有するマスタの種類。探索はこれらを通り抜けない（'explore'）。
sharedMasterKinds :: [NodeKind]
sharedMasterKinds = [PolicyNode, AccountNode, SubaccountNode, CounterpartyNode, OfficeNode, TemplateNode]


nodeLabel :: NodeRef -> Text
nodeLabel = \case
    EntityNode ref -> displayRef ref
    FigureNode ref -> displayRef (RefReport (figureRefReport ref)) <> "/" <> figureRefKey ref
    TemplateNodeRef i -> displayId i


entity :: EntityRef -> NodeRef
entity = EntityNode
