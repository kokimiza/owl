-- | 記録の識別子と種類の語
module Query.Export.Node
    ( nodeRefId
    , nodeRefDisplay
    , nodeKindCode
    )
where

import Data.Text (Text)

import Data.Text qualified as T

import Domain.Shared.Id (LineId (..), displayId, displayPolicyRef)
import Domain.Shared.Ref (EntityRef (..), displayRef)
import Query.Export.Value
import Query.Traceability (FigureRef (..), NodeKind (..), NodeRef (..))


nodeRefId :: NodeRef -> Text
nodeRefId = \case
    FigureNode (FigureRef report key) -> idText report <> ":" <> key
    TemplateNodeRef i -> idText i
    EntityNode ref -> case ref of
        RefEvidence i -> idText i
        RefObservation i -> idText i
        RefFact i -> idText i
        RefPolicy policy -> displayPolicyRef policy
        RefAssessment i -> idText i
        RefDecision i -> idText i
        RefJournal i -> idText i
        RefLine (LineId entry line) -> idText entry <> "/" <> T.show line
        RefClearing i -> idText i
        RefReconciliation i -> idText i
        RefResource i -> idText i
        RefImport i -> idText i
        RefAccount i -> idText i
        RefClose i -> idText i
        RefReport i -> idText i
        RefOffice i -> idText i
        RefCounterparty i -> idText i
        RefSubaccount i -> idText i
        RefContract i -> idText i


nodeRefDisplay :: NodeRef -> Text
nodeRefDisplay = \case
    FigureNode (FigureRef report key) -> displayId report <> ":" <> key
    TemplateNodeRef i -> displayId i
    EntityNode ref -> displayRef ref


nodeKindCode :: NodeKind -> Text
nodeKindCode = \case
    EvidenceNode -> "evidence"
    ObservationNode -> "observation"
    FactNode -> "fact"
    PolicyNode -> "policy"
    AssessmentNode -> "assessment"
    DecisionNode -> "decision"
    JournalNode -> "journal"
    LineNode -> "line"
    ClearingNode -> "clearing"
    ReconciliationNode -> "reconciliation"
    ResourceNode -> "resource"
    ImportNode -> "import"
    AccountNode -> "account"
    CloseNode -> "close"
    ReportNode -> "report"
    FigureNodeKind -> "figure"
    OfficeNode -> "office"
    CounterpartyNode -> "counterparty"
    ContractNode -> "contract"
    SubaccountNode -> "subaccount"
    TemplateNode -> "template"
