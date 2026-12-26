-- | 関係とノードのグループ（読む状態の部分ごと）
module Query.Traceability.Groups
    ( stateEdges
    , selectStateEdges
    , edgeGroupsOf
    , nodeGroupsOf
    , edgeGroups
    , stateNodes
    , stateNodesWithin
    , nodeGroups
    )
where

import Data.List (unfoldr)
import Data.Map.Strict (Map)
import Data.Set (Set)
import GHC.Conc (par)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, bookLedger)
import Domain.Shared.Id (LineId)
import Query.ReportBreakdowns (ReportBreakdowns)
import Query.TracePart
import Query.TracePart.Scope
import Query.Traceability.Edge
import Query.Traceability.Node
import Query.Traceability.RecordEdges
import Query.Traceability.RecordGaps
import Query.Traceability.RecordNodes
import Query.Traceability.ReportEdges
import Query.Traceability.ReportNodes
import Query.Traceability.Summary

import Domain.Ledger.Journal qualified as Journal


stateEdges :: ReportBreakdowns -> BookState -> [Edge]
stateEdges breakdowns state = concatMap (buildGroup everything state) (edgeGroups breakdowns)


{- | 現在の状態の関係から、条件に合うものを選ぶ関数（'stateEdges' から選ぶのと同じ関係。並びは、同一性の同じものの
間でだけ同じ）。状態だけを渡した関数を、段（@frontier@）と条件を変えて使い回す。@wanted@ は、段のノードにつながる関係だけを
選ぶ条件にする。@contributors@ があれば、報告書の行への寄与は、その明細の分だけを作る。

すべての関係を作っては捨てる流し読みなので、いくつかに分けて並行に評価する（結果は変わらない）。関係の大半は仕訳のもの
なので、仕訳だけを読むグループは、仕訳を等分する。分け方は先に一度だけ求める（分ける計算を待ち合うと並行にならない）。
-}
selectStateEdges
    :: ReportBreakdowns -> BookState -> Set NodeRef -> Maybe (Set LineId) -> (Edge -> Bool) -> [Edge]
selectStateEdges breakdowns state = scopes `seq` select
    where
        -- 後で使う値そのものを並行に評価する（使わない式を渡すと、評価する前に捨てられる）
        select frontier contributors wanted = concat (foldr par selected selected)
            where
                selected =
                    [ evaluated (filter wanted (buildGroup scope state group))
                    | group <- edgeGroups breakdowns
                    , -- 表示行につながる関係は、報告書を読むグループだけが作る
                    PartReports `Set.member` groupParts group || not onlyFigures
                    , scope <-
                        if groupParts group == Set.singleton PartLedger
                            then scopes
                            else [everything {scopeContributors = contributors}]
                    ]
                onlyFigures = all ((== FigureNodeKind) . nodeKindOf) frontier
        evaluated edges = length edges `seq` edges
        scopes = foldr seq slices slices
            where
                slices = [entries `seq` everything {scopeEntries = Just entries} | entries <- entrySlices]
        entrySlices = map Set.fromList (slicesOf 32 (map Journal.entryId entriesOf))
        entriesOf = Journal.findPostedEntries ledger <> Journal.findDraftEntries ledger
        ledger = bookLedger state


-- | およそ @n@ 等分する。
slicesOf :: Int -> [a] -> [[a]]
slicesOf n xs = takeWhile (not . null) (unfoldr (Just . splitAt (length xs `div` n + 1)) xs)


-- | 関係のグループごとの、読む状態の部分と、すべてを作ったときの関係（検査のため）。
edgeGroupsOf :: ReportBreakdowns -> BookState -> [(Set Part, [Edge])]
edgeGroupsOf breakdowns state = [(groupParts group, buildGroup everything state group) | group <- edgeGroups breakdowns]


-- | ノードのグループごとの、読む状態の部分と、すべてを作ったときのノードの識別子（検査のため）。
nodeGroupsOf :: BookState -> [(Set Part, [NodeRef])]
nodeGroupsOf state = [(groupParts group, map summaryRef (buildGroup everything state group)) | group <- nodeGroups]


{- | 関係のグループ（'projectTrace' は、Tx が変えた部分を読むグループだけを作り直す）。
それぞれの関係は、グループが読んだ記録だけから決まる。件数の増える記録（@changed*@）は、Tx が変えたものだけを読む。
報告書の寄与明細は状態になく、履歴から計算した @breakdowns@ を使う（確定した後は変わらない）。
-}
edgeGroups :: ReportBreakdowns -> [Group Edge]
edgeGroups breakdowns =
    [ groupOf (map evidenceEdge <$> changedEvidenceLinks)
    , groupOf (concatMap observationEdges <$> changedObservations)
    , groupOf (map importEdge <$> changedImports)
    , groupOf (map factEdge <$> changedFactLinks)
    , groupOf (concatMap decisionEdges <$> changedDecisions)
    , groupOf (concatMap journalEdges <$> changedEntries)
    , groupOf (concatMap clearingEdges <$> changedClearings)
    , groupOf (concatMap reconciliationEdges <$> changedReconciliations)
    , groupOf (map pairEdge <$> changedPairs)
    , groupOf (concatMap . reportEdges breakdowns <$> contributionsInScope <*> changedReports)
    , groupOf (concatMap closeEdges <$> allCloses)
    , groupOf (concatMap assetEdges <$> changedResources)
    , groupOf (concatMap assessmentEdges <$> allAssessments)
    , groupOf (concatMap templateEdges <$> allTemplates)
    ]


-- ノードの要約 ---------------------------------------------------------------

stateNodes :: BookState -> Map NodeRef NodeSummary
stateNodes = stateNodesWithin everything (const True)


-- | 範囲 @scope@ の記録のノードのうち、@kept@ のものだけの要約。
stateNodesWithin :: ItemScope -> (NodeRef -> Bool) -> BookState -> Map NodeRef NodeSummary
stateNodesWithin scope kept state =
    Map.fromList
        [ (summaryRef node, node {summaryGaps = summaryGaps node <> gapsOf (summaryRef node)})
        | group <- nodeGroups
        , node <- buildGroup scope state group
        , kept (summaryRef node)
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
