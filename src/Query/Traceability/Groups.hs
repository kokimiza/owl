-- | 関係とノードのグループ（読む状態の部分ごと）
module Query.Traceability.Groups
    ( stateEdges
    , edgeGroupsOf
    , nodeGroupsOf
    , edgeGroups
    , stateNodes
    , nodeGroups
    )
where

import Data.Map.Strict (Map)
import Data.Set (Set)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState)
import Query.TracePart
import Query.Traceability.Edge
import Query.Traceability.Node
import Query.Traceability.RecordEdges
import Query.Traceability.RecordGaps
import Query.Traceability.RecordNodes
import Query.Traceability.ReportEdges
import Query.Traceability.ReportNodes
import Query.Traceability.Summary


stateEdges :: BookState -> [Edge]
stateEdges state = concatMap (buildGroup everything state) edgeGroups


-- | 関係のグループごとの、読む状態の部分と、すべてを作ったときの関係（検査のため）。
edgeGroupsOf :: BookState -> [(Set Part, [Edge])]
edgeGroupsOf state = [(groupParts group, buildGroup everything state group) | group <- edgeGroups]


-- | ノードのグループごとの、読む状態の部分と、すべてを作ったときのノードの識別子（検査のため）。
nodeGroupsOf :: BookState -> [(Set Part, [NodeRef])]
nodeGroupsOf state = [(groupParts group, map summaryRef (buildGroup everything state group)) | group <- nodeGroups]


{- | 関係のグループ（'projectTrace' は、Tx が変えた部分を読むグループだけを作り直す）。
それぞれの関係は、グループが読んだ記録だけから決まる。件数の増える記録（@changed*@）は、Tx が変えたものだけを読む。
-}
edgeGroups :: [Group Edge]
edgeGroups =
    [ groupOf (map evidenceEdge <$> changedEvidenceLinks)
    , groupOf (concatMap observationEdges <$> changedObservations)
    , groupOf (map importEdge <$> changedImports)
    , groupOf (map factEdge <$> changedFactLinks)
    , groupOf (concatMap decisionEdges <$> changedDecisions)
    , groupOf (concatMap journalEdges <$> changedEntries)
    , groupOf (concatMap clearingEdges <$> changedClearings)
    , groupOf (concatMap reconciliationEdges <$> changedReconciliations)
    , groupOf (map pairEdge <$> changedPairs)
    , groupOf (concatMap reportEdges <$> changedReports)
    , groupOf (concatMap closeEdges <$> allCloses)
    , groupOf (concatMap assetEdges <$> changedResources)
    , groupOf (concatMap assessmentEdges <$> allAssessments)
    , groupOf (concatMap templateEdges <$> allTemplates)
    ]


-- ノードの要約 ---------------------------------------------------------------

stateNodes :: BookState -> Map NodeRef NodeSummary
stateNodes state =
    Map.fromList
        [ (summaryRef node, node {summaryGaps = summaryGaps node <> gapsOf (summaryRef node)})
        | group <- nodeGroups
        , node <- buildGroup everything state group
        ]
    where
        gapsOf = currentGaps state


{- | ノードのグループ。件数の増える記録（@changed*@）は、Tx が変えたもの（仕訳はその明細も、報告書は表示行も）だけを読む。
同じノードを作るグループが二つあるときは、後のものを正とする（差し替えの先が登録済みなら、登録した証憑が正）。
-}
nodeGroups :: [Group NodeSummary]
nodeGroups =
    [ groupOf (map successorNode <$> unregisteredSuccessors)
    , groupOf (map evidenceNode <$> changedEvidence)
    , groupOf (map observationNode <$> changedObservations)
    , groupOf (map factNode <$> changedFacts)
    , groupOf (map policyNode <$> changedPolicies)
    , groupOf (map decisionNode <$> changedDecisions)
    , groupOf (concatMap journalNodes <$> changedEntries)
    , groupOf (map clearingNode <$> changedClearings)
    , groupOf (map reconciliationNode <$> allReconciliations)
    , groupOf (concatMap reportNodes <$> changedReports)
    , groupOf (map closeNode <$> allCloses)
    , groupOf (concatMap accountNodes <$> allAccounts)
    , groupOf (map resourceNode <$> changedResources)
    , groupOf (map importNode <$> changedImports)
    , groupOf (map officeNode <$> allOffices)
    , groupOf (map counterpartyNode <$> allCounterparties)
    , groupOf (map assessmentNode <$> allAssessments)
    , groupOf (map templateNode <$> allTemplates)
    ]
