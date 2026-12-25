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
    , projectionTxOrder
    , projectionMerges
    , projectionExcluded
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
    , edgesFrom
    , edgesTo

      -- * 探索
    , Direction (..)
    , AsOf (..)
    , GraphQuery (..)
    , defaultGraphQuery
    , TraceTree (..)
    , explore

      -- * 由来と完全性
    , Provenance (..)
    , provenance
    , TraceProblem (..)
    , traceProblems
    )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book
    ( BookState
    , Lineage (..)
    , TxHeader (..)
    , TxLink (..)
    , bookEvidence
    , bookStorage
    , emptyBookState
    , excludedTxs
    , linearize
    )
import Domain.Event (DomainEvent (..))
import Domain.Shared.Actor (Actor)
import Domain.Shared.DateRange (DateRange, containsDay)
import Domain.Shared.Id (Id, Kind (..), LineId (..), displayId, displayPolicyRef)
import Domain.Shared.Money (Currency (JPY), Money (..), minor, toMoney)
import Domain.Shared.Reason (Reason)
import Domain.Shared.Ref (EntityRef (..), displayRef)
import Query.TracePart

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
import Domain.Book.State qualified as BookState
import Domain.Clearing qualified as Clearing
import Domain.Closing qualified as Closing
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Master.Office qualified as Office
import Domain.Policy qualified as Policy
import Domain.Reconciliation qualified as Reconciliation
import Domain.Reporting qualified as Report
import Domain.Storage qualified as Storage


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
    | Corrects
    | Supersedes
    | ContributesTo
    | AppliesPolicy
    | BelongsTo
    | PostsTo
    deriving stock (Bounded, Enum, Eq, Ord, Show)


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


nodeKindOf :: NodeRef -> NodeKind
nodeKindOf = \case
    EntityNode ref -> entityNodeKind ref
    FigureNode _ -> FigureNodeKind
    TemplateNodeRef _ -> TemplateNode


-- | 多くの記録が共有するマスタの種類。探索はこれらを通り抜けない（'explore'）。
sharedMasterKinds :: [NodeKind]
sharedMasterKinds = [PolicyNode, AccountNode, SubaccountNode, CounterpartyNode, OfficeNode, TemplateNode]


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


-- | 根拠を辿れない不足（FR-TRC-025）。不足と、調査して存在しない宣言とを区別する。
data Gap
    = -- | 判断のない仕訳（手動仕訳・開始残高で参照もない）
      NoDecision
    | -- | 事実のない判断
      NoFact
    | -- | 適用した方針が記録されていない、または方針の版が見つからない
      NoPolicy
    | -- | 測定・見積りの判断に計算過程がない（FR-TRC-014）
      NoCalculation
    | -- | 証憑未登録（未調査）
      EvidenceMissing
    | -- | 証憑が存在しない理由の宣言（未入手・紛失・取得不能・不要・法令上の例外）
      EvidenceWaived Evidence.WaiverKind Reason
    | EvidenceFileMissing
    | EvidenceFileAltered
    | -- | 原本の所在・ハッシュを確認していない（過去の確認を現在の状態としない）
      EvidenceNotChecked
    | DanglingReferenceGap NodeRef
    | -- | 状態だけから構築したため記録 Tx が分からない
      TxUnknown
    | -- | 表示行の金額のうち構成要素と影響額で説明できない部分
      UnexplainedAmount Money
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


-- 射影 -----------------------------------------------------------------------

data TraceProjection = TraceProjection {
    projState :: BookState
    , projEdges :: [Edge]
    , projNodes :: Map NodeRef NodeSummary
    , projTxOrder :: [TxRef]
    , projMerges :: [TxRef]
    , projExcluded :: [TxRef]
    , projFromHistory :: Bool
    }
    deriving stock (Eq, Show)


projectionState :: TraceProjection -> BookState
projectionState = projState


projectionEdges :: TraceProjection -> [Edge]
projectionEdges = projEdges


projectionNodes :: TraceProjection -> Map NodeRef NodeSummary
projectionNodes = projNodes


projectionTxOrder :: TraceProjection -> [TxRef]
projectionTxOrder = projTxOrder


-- | 統合 Tx・解決 Tx（会計グラフには出さず、履歴として分けて示す。FR-GRP-011）。
projectionMerges :: TraceProjection -> [TxRef]
projectionMerges = projMerges


-- | 解決 Tx で除外された Tx（イベントは適用されていない）。
projectionExcluded :: TraceProjection -> [TxRef]
projectionExcluded = projExcluded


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
projectTraceBy changed history
    | null history = Right (buildProjection emptyBookState [] [] [] True Map.empty Map.empty)
    | otherwise = do
        lineage <- case linearize (map fst history) of
            Left errors -> Left (InvalidHistory (T.pack (show errors)))
            Right lineage -> Right lineage
        let
            eventsOf = Map.fromList [(txId h, es) | (h, es) <- history]
            ordered = lineageOrder lineage
            excludedIds = excludedTxs ordered
            merges = [txRefOf h | h <- ordered, isMerge (txLink h)]
            excluded = [txRefOf h | h <- ordered, txId h `Set.member` excludedIds]
            step (state, seenEdges, seenNodes) header =
                let
                    events =
                        if txId header `Set.member` excludedIds
                            then []
                            else Map.findWithDefault [] (txId header) eventsOf
                    state' = BookState.recordTransaction header (foldl' BookState.applyEvent state events)
                    (parts, scope) = changed state' events
                    affected :: Group a -> Bool
                    affected group = not (Set.disjoint (groupParts group) parts)
                    edgesNow = concat [buildGroup scope state' group | group <- edgeGroups, affected group]
                    seenEdges' = foldl' recordEdge seenEdges edgesNow
                    -- 記録済みなら先の記録を正とし、終了したときだけ終了 Tx を刻む（'mergeEdgeRecord'）
                    recordEdge acc edge =
                        Map.insertWith
                            (\new old -> mergeEdgeRecord old new)
                            (edgeKey edge)
                            (edge {edgeRecordedIn = Just (txRefOf header)})
                            acc
                    seenNodes' =
                        foldl'
                            ( \acc ref ->
                                if ref `Map.member` acc
                                    then acc
                                    else Map.insert ref (txRefOf header) acc
                            )
                            seenNodes
                            [summaryRef node | group <- nodeGroups, affected group, node <- buildGroup scope state' group]
                in
                    -- 次の Tx の前に評価しきる（途中の状態を未評価のまま連ねて、すべての Tx の時点の状態を抱えない）
                    state' `seq` seenEdges' `seq` seenNodes' `seq` (state', seenEdges', seenNodes')
            (finalState, edgeRecords, nodeRecords) =
                foldl' step (emptyBookState, Map.empty, Map.empty) ordered
        pure
            ( buildProjection
                finalState
                (map txRefOf ordered)
                merges
                excluded
                True
                edgeRecords
                nodeRecords
            )
    where
        isMerge = \case
            Merges _ _ -> True
            Resolves _ _ _ _ -> True
            _ -> False


-- | 状態だけから構築する。記録 Tx は不明として 'TxUnknown' で示す。
projectTraceState :: BookState -> TraceProjection
projectTraceState state = buildProjection state [] [] [] False Map.empty Map.empty


txRefOf :: TxHeader -> TxRef
txRefOf header = TxRef (txId header) (txRecordedAt header) (txActor header)


-- | 関係の同一性（状態の変化で金額・適用日が変われば別の関係として記録する）。
edgeKey :: Edge -> (RelationKind, NodeRef, NodeRef, Maybe Money, Maybe Day)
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


buildProjection
    :: BookState
    -> [TxRef]
    -> [TxRef]
    -> [TxRef]
    -> Bool
    -> Map (RelationKind, NodeRef, NodeRef, Maybe Money, Maybe Day) Edge
    -> Map NodeRef TxRef
    -> TraceProjection
buildProjection state txOrder merges excluded fromHistory edgeRecords nodeRecords =
    TraceProjection
        state
        edges
        nodes
        txOrder
        merges
        excluded
        fromHistory
    where
        -- 関係の同一性（'edgeKey'）ごとにまとめて記録と突き合わせ、その順に並べる
        currentEdges = Map.fromListWith (flip (<>)) [(edgeKey e, [e]) | e <- stateEdges state]
        edges =
            concat . Map.elems $
                Map.mergeWithKey
                    (\_ current recorded -> Just (map (`withRecord` recorded) current))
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
        baseNodes = stateNodes state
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


nodeLabel :: NodeRef -> Text
nodeLabel = \case
    EntityNode ref -> displayRef ref
    FigureNode ref -> displayRef (RefReport (figureRefReport ref)) <> "/" <> figureRefKey ref
    TemplateNodeRef i -> displayId i


nodeSummary :: TraceProjection -> NodeRef -> Maybe NodeSummary
nodeSummary projection ref = Map.lookup ref (projNodes projection)


edgesFrom :: TraceProjection -> NodeRef -> [Edge]
edgesFrom projection ref = [e | e <- projEdges projection, edgeFrom e == ref]


edgesTo :: TraceProjection -> NodeRef -> [Edge]
edgesTo projection ref = [e | e <- projEdges projection, edgeTo e == ref]


-- 関係の導出 -----------------------------------------------------------------

mkEdge :: RelationKind -> NodeRef -> NodeRef -> Edge
mkEdge relation from to = Edge relation from to Nothing Nothing Nothing Nothing Nothing Nothing True


entity :: EntityRef -> NodeRef
entity = EntityNode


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
    where
        templateEdges t =
            [ mkEdge PostsTo (TemplateNodeRef (JournalTemplate.journalTemplateId t)) (entity target)
            | target <-
                nubOrd
                    [ ref
                    | line <- toList (JournalTemplate.jtLines (JournalTemplate.journalTemplateContent t))
                    , ref <-
                        RefAccount (JournalTemplate.tlAccount line)
                            : [RefSubaccount s | Just s <- [JournalTemplate.tlSubaccount line]]
                    ]
            ]
        evidenceEdge link =
            ( mkEdge
                EvidencedBy
                (entity (Evidence.linkSubject link))
                (entity (RefEvidence (Evidence.linkedEvidence link)))
            ) {
                edgeEndedReason = case Evidence.linkStatus link of
                    Evidence.Unlinked reason -> Just reason
                    Evidence.Linked -> Nothing
                , edgeActive = Evidence.linkStatus link == Evidence.Linked
                }
        observationEdges o =
            mkEdge
                ObservedFrom
                (entity (RefObservation (Ingestion.observationId o)))
                (entity (RefImport (Ingestion.observationBatch o)))
                : resolutionEdges
            where
                resolutionEdges = case Ingestion.observationResolution o of
                    Ingestion.Identified fact _actor reason ->
                        [ ( mkEdge
                                Identifies
                                (entity (RefObservation (Ingestion.observationId o)))
                                (entity (RefFact fact))
                          ) {
                            edgeAmount = Just (Ingestion.rowAmount (Ingestion.observationNormalized o))
                            , edgeEffectiveOn = Just (Ingestion.rowDate (Ingestion.observationNormalized o))
                            , edgeReason = Just reason
                            }
                        ]
                    Ingestion.Duplicate other _ ->
                        [ mkEdge
                            DuplicateOf
                            (entity (RefObservation (Ingestion.observationId o)))
                            (entity (RefObservation other))
                        ]
                    _ -> []
        importEdge batch =
            mkEdge
                ObservedFrom
                (entity (RefImport (Ingestion.importId batch)))
                (entity (RefEvidence (Ingestion.batchSource batch)))
        factEdge link =
            ( mkEdge
                relation
                (entity (RefFact (Fact.factLinkFrom link)))
                (entity (RefFact (Fact.factLinkTo link)))
            ) {
                edgeAmount = Fact.factLinkAmount link
                , edgeEndedReason = case Fact.factLinkStatus link of
                    Fact.FactLinkRevokedStatus reason -> Just reason
                    Fact.FactLinkActive -> Nothing
                , edgeActive = Fact.factLinkStatus link == Fact.FactLinkActive
                }
            where
                relation = case Fact.factLinkKind link of
                    Fact.Settles -> Settles
                    Fact.Returns -> Returns
                    Fact.Refunds -> Refunds
                    Fact.RelatedTo -> RelatedTo
                    Fact.Modifies -> Modifies
        decisionEdges decision =
            [ (mkEdge relation (entity (RefDecision (Decision.decisionId decision))) (entity subject)) {
                edgeAmount = decisionAmount decision
                , edgeEffectiveOn = Just (Decision.inputEffectiveOn (Decision.decisionInput decision))
                , -- 方針の定型の処理は理由の文を持たない（方針は適用方針の辺、処理は判断の名前に示す）
                  edgeReason = case Decision.decisionReason decision of
                    Decision.StatedReason reason -> Just reason
                    Decision.PolicyRoutine -> Nothing
                , edgeActive = case Decision.decisionStatus decision of
                    Decision.Withdrawn _ -> False
                    _ -> True
                , edgeEndedReason = case Decision.decisionStatus decision of
                    Decision.Withdrawn reason -> Just reason
                    _ -> Nothing
                }
            | subject <- toList (Decision.inputSubjects (Decision.decisionInput decision))
            , let
                relation = case Decision.inputKind (Decision.decisionInput decision) of
                    Decision.Recognition -> Recognizes
                    Decision.NonRecognition -> Recognizes
                    Decision.Measurement -> Measures
                    Decision.Estimate -> Measures
                    _ -> DerivedFrom
            ]
                <> [ ( mkEdge
                        AppliesPolicy
                        (entity (RefDecision (Decision.decisionId decision)))
                        (entity (RefPolicy policy))
                     ) {
                        edgeEffectiveOn = Just (Decision.inputEffectiveOn (Decision.decisionInput decision))
                        }
                   | Just policy <- [Decision.decisionPolicy decision]
                   ]
                <> [ ( mkEdge
                        Supersedes
                        (entity (RefDecision successor))
                        (entity (RefDecision (Decision.decisionId decision)))
                     ) {
                        edgeReason = Just reason
                        }
                   | Decision.Superseded successor reason <- [Decision.decisionStatus decision]
                   ]
        journalEdges entry = originEdges <> concatMap lineEdges (Journal.journalLines entry)
            where
                originEdges = case Journal.origin entry of
                    Journal.FromDecisions decisions ->
                        [derived decision | decision <- toList decisions]
                    Journal.Manual _ -> []
                    Journal.OpeningBalance _ -> []
                    Journal.FromRecurrence _ -> []
                    Journal.FromAllocation _ _ -> []
                    Journal.FromSchedule _ _ -> []
                    Journal.ScheduledReversalOf original ->
                        [ (mkEdge Reverses (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                            edgeEffectiveOn = Just (Journal.accountingDate entry)
                            }
                        ]
                    Journal.ReversalOf original reason ->
                        [ (mkEdge Reverses (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                            edgeEffectiveOn = Just (Journal.accountingDate entry)
                            , edgeReason = Just reason
                            }
                        ]
                    Journal.CorrectionOf original reason decisions ->
                        (mkEdge Corrects (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                            edgeEffectiveOn = Just (Journal.accountingDate entry)
                            , edgeReason = Just reason
                            }
                            : [derived decision | decision <- toList decisions]
                    Journal.AdjustmentOf original decisions ->
                        (mkEdge Corrects (entity (RefJournal (Journal.entryId entry))) (entity (RefJournal original))) {
                            edgeEffectiveOn = Just (Journal.accountingDate entry)
                            }
                            : [derived decision | decision <- toList decisions]
                    where
                        derived decision =
                            ( mkEdge
                                DerivedFrom
                                (entity (RefJournal (Journal.entryId entry)))
                                (entity (RefDecision decision))
                            ) {
                                edgeEffectiveOn = Just (Journal.accountingDate entry)
                                }
                lineEdges line =
                    let
                        lineRef = entity (RefLine (LineId (Journal.entryId entry) (Journal.lineNo line)))
                    in
                        [ (mkEdge BelongsTo lineRef (entity (RefJournal (Journal.entryId entry)))) {
                            edgeAmount = Just (toMoney (Journal.lineAmount line))
                            , edgeEffectiveOn = Just (Journal.accountingDate entry)
                            }
                        , (mkEdge PostsTo lineRef (entity (RefAccount (Journal.lineAccount line)))) {
                            edgeAmount = Just (Money JPY (Journal.signedAmount line))
                            , edgeEffectiveOn = Just (Journal.accountingDate entry)
                            }
                        ]
                            <> [ mkEdge DerivedFrom lineRef (entity (RefResource resource))
                               | Just resource <- [Journal.lineResource line]
                               ]
                            <> [ mkEdge BelongsTo lineRef (entity (RefSubaccount subaccount))
                               | Just subaccount <- [Journal.lineSubaccount line]
                               ]
        clearingEdges clearing =
            let
                clearingRef = entity (RefClearing (Clearing.clearingId clearing))
                ended = case Clearing.clearingStatus clearing of
                    Clearing.Cancelled reason -> Just reason
                    Clearing.Active -> Nothing
                stamp edge =
                    edge {
                        edgeEffectiveOn = Just (Clearing.appliedOn clearing)
                        , edgeActive = Clearing.clearingStatus clearing == Clearing.Active
                        , edgeEndedReason = ended
                        }
            in
                concat
                    [ [ stamp
                            ( mkEdge
                                Allocates
                                (entity (RefLine (Clearing.resolution allocation)))
                                (entity (RefLine (Clearing.origination allocation)))
                            ) {
                                edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                                }
                      , stamp
                            (mkEdge Clears clearingRef (entity (RefLine (Clearing.origination allocation)))) {
                                edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                                }
                      , stamp
                            (mkEdge Clears clearingRef (entity (RefLine (Clearing.resolution allocation)))) {
                                edgeAmount = Just (toMoney (Clearing.allocatedAmount allocation))
                                }
                      ]
                    | allocation <- Clearing.allocationList clearing
                    ]
                    <> [ (mkEdge Corrects clearingRef (entity (RefClearing replaced))) {
                            edgeEffectiveOn = Just (Clearing.appliedOn clearing)
                            }
                       | Just replaced <- [Clearing.replaces clearing]
                       ]
        reconciliationEdges rec =
            [ mkEdge
                Supersedes
                (entity (RefReconciliation successor))
                (entity (RefReconciliation (Reconciliation.reconciliationId rec)))
            | Reconciliation.ReconciliationSupersededStatus successor _ _ <-
                [Reconciliation.reconciliationStatus rec]
            ]
                <> [ mkEdge
                        DerivedFrom
                        (entity (RefReconciliation (Reconciliation.reconciliationId rec)))
                        (entity (RefImport source))
                   | source <- Reconciliation.reconciliationSources rec
                   ]
        pairEdge (PairedLine rec pair amount) =
            ( mkEdge
                ReconcilesWith
                (entity (RefObservation (Reconciliation.pairObservation pair)))
                (entity (RefLine (Reconciliation.pairLine pair)))
            ) {
                edgeAmount = amount
                , edgeReason = case Reconciliation.pairBasis pair of
                    Reconciliation.ManuallyPaired reason -> Just reason
                    Reconciliation.ViaTrace _ _ -> Nothing
                , edgeActive = case Reconciliation.reconciliationStatus rec of
                    Reconciliation.ReconciliationSupersededStatus _ _ _ -> False
                    _ -> True
                }
        reportEdges report =
            let
                reportRef = entity (RefReport (Report.finalizedId report))
                figures = flattenFigures (Report.statementFigures (Report.finalizedStatement report))
            in
                concatMap figureEdges figures
                    <> lineageEdges reportRef (Report.reportLineage (Report.finalizedEdition report))
                    <> [ mkEdge AppliesPolicy reportRef (entity (RefPolicy policy))
                       | policy <- Report.statementPolicies (Report.finalizedStatement report)
                       ]
            where
                figureEdges figure =
                    [ ( mkEdge
                            ContributesTo
                            (entity (RefLine line))
                            (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
                      ) {
                        edgeAmount = Just amount
                        }
                    | (line, amount) <- Report.figureContributions figure
                    ]
                        <> [ ( mkEdge
                                BelongsTo
                                (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey child)))
                                (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
                             ) {
                                edgeAmount = Just (Report.figureAmount child)
                                }
                           | child <- Report.figureChildren figure
                           ]
                        <> [ ( mkEdge
                                DerivedFrom
                                (FigureNode (FigureRef (Report.finalizedId report) (Report.figureKey figure)))
                                (entity (RefDecision decision))
                             ) {
                                edgeAmount = Just amount
                                }
                           | (decision, amount) <- Report.figureEffects figure
                           ]
                lineageEdges reportRef = \case
                    Report.Original -> []
                    Report.Replaces target reason ->
                        [(mkEdge Supersedes reportRef (entity (RefReport target))) {edgeReason = Just reason}]
                    Report.Restates target decisions ->
                        mkEdge Corrects reportRef (entity (RefReport target))
                            : [mkEdge DerivedFrom reportRef (entity (RefDecision d)) | d <- toList decisions]
                    Report.RetrospectivelyApplies target policy decisions ->
                        mkEdge Corrects reportRef (entity (RefReport target))
                            : mkEdge AppliesPolicy reportRef (entity (RefPolicy policy))
                            : [mkEdge DerivedFrom reportRef (entity (RefDecision d)) | d <- toList decisions]
                    Report.Reclassifies target reason ->
                        [(mkEdge Corrects reportRef (entity (RefReport target))) {edgeReason = Just reason}]
        closeEdges close =
            [ mkEdge DerivedFrom (entity (RefClose (Closing.closeId close))) (entity (RefReport report))
            | report <- Closing.closeReports close
            ]
                <> [ mkEdge AppliesPolicy (entity (RefClose (Closing.closeId close))) (entity (RefPolicy policy))
                   | policy <- Closing.closePolicies close
                   ]
        assetEdges resource =
            [ mkEdge DerivedFrom (entity (RefResource (Asset.resourceId resource))) (entity (RefFact fact))
            | fact <- Asset.acquisitionFacts (Asset.resourceInput resource)
            ]
        assessmentEdges a =
            [ mkEdge DerivedFrom (entity (RefAssessment (Assessment.assessmentId a))) (entity subject)
            | Assessment.ErrorContent subjects _ _ _ _ _ _ <- [Assessment.assessmentContent a]
            , subject <- toList subjects
            ]


flattenFigures :: [Report.Figure] -> [Report.Figure]
flattenFigures = concatMap (\f -> f : flattenFigures (Report.figureChildren f))


decisionAmount :: Decision.AccountingDecision -> Maybe Money
decisionAmount decision =
    case Decision.inputCalculation (Decision.decisionInput decision) of
        Just calculation -> Just (Decision.calculationResult calculation)
        Nothing -> case Decision.decisionOutcome decision of
            Decision.Postings postings _ ->
                Just
                    ( Money
                        JPY
                        ( sum
                            [ minor (toMoney (Journal.liAmount line))
                            | line <- toList postings
                            , Journal.liSide line == Account.Debit
                            ]
                        )
                    )
            Decision.NoPosting _ -> Nothing


-- ノードの要約 ---------------------------------------------------------------

stateNodes :: BookState -> Map NodeRef NodeSummary
stateNodes state =
    Map.fromList
        [ (summaryRef node, node {summaryGaps = summaryGaps node <> currentGaps state (summaryRef node)})
        | group <- nodeGroups
        , node <- buildGroup everything state group
        ]


{- | 要約の不足のうち、そのノードの記録のほかの部分（証憑・保存先）から分かるもの。射影の記録には使わず、
最後の状態の要約にだけ足す（証憑や保存先が変わるたびに、ノードを作り直さない）。
-}
currentGaps :: BookState -> NodeRef -> [Gap]
currentGaps state = \case
    EntityNode (RefEvidence i) | isJust (Evidence.findEvidence i (bookEvidence state)) -> evidenceFileGaps state i
    EntityNode subject@(RefFact _) -> subjectEvidenceGaps state subject
    EntityNode subject@(RefDecision _) -> subjectEvidenceGaps state subject
    _ -> []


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
    where
        summary ref label = labelled ref (NamedLabel label)
        labelled ref label amount date status gaps =
            NodeSummary ref (nodeKindOf ref) label amount date status Nothing gaps
        -- 利用者が確かめた値だけを示す（読み取っただけの値を記録の値として見せない）
        confirmed :: (Evidence.DocumentFields -> Maybe a) -> Evidence.Evidence -> Maybe a
        confirmed field e = case Evidence.readField field e of
            Evidence.ConfirmedValue v -> Just v
            _ -> Nothing
        evidenceNode e =
            summary
                (entity (RefEvidence (Evidence.evidenceId e)))
                ( fromMaybe
                    (nodeLabel (entity (RefEvidence (Evidence.evidenceId e))))
                    (Evidence.evidenceNote e <|> confirmed Evidence.dfCounterpartyName e)
                )
                (confirmed Evidence.dfAmount e)
                (confirmed Evidence.dfTransactionDate e)
                ( case Evidence.evidenceStatus e of
                    Evidence.Current -> NodeActive
                    Evidence.Superseded successor reason ->
                        NodeSuperseded (entity (RefEvidence successor)) (Just reason)
                    Evidence.Withdrawn reason -> NodeWithdrawn reason
                )
                []
        successorNode successor =
            let
                ref = entity (RefEvidence successor)
            in
                summary ref (nodeLabel ref) Nothing Nothing NodeActive []
        observationNode o =
            summary
                (entity (RefObservation (Ingestion.observationId o)))
                (Ingestion.rowDescription (Ingestion.observationNormalized o))
                (Just (Ingestion.rowAmount (Ingestion.observationNormalized o)))
                (Just (Ingestion.rowDate (Ingestion.observationNormalized o)))
                NodeActive
                []
        factNode f =
            summary
                (entity (RefFact (Fact.factId f)))
                (Fact.description (Fact.revisionContent (Fact.currentRevision f)))
                (Just (Fact.amount (Fact.revisionContent (Fact.currentRevision f))))
                (Just (Fact.occurredOn (Fact.dates (Fact.revisionContent (Fact.currentRevision f)))))
                ( case Fact.factStatus f of
                    Fact.Draft -> NodeDraft
                    Fact.Confirmed -> NodeActive
                    Fact.Retracted reason _ -> NodeRetracted reason
                )
                []
        policyNode v =
            summary
                (entity (RefPolicy (Policy.versionRef v)))
                (displayPolicyRef (Policy.versionRef v))
                Nothing
                (Just (Policy.versionEffectiveFrom v))
                NodeActive
                []
        decisionNode d =
            labelled
                (entity (RefDecision (Decision.decisionId d)))
                (DecisionLabel (Decision.inputKind input) (Decision.inputTreatment input))
                (decisionAmount d)
                (Just (Decision.inputEffectiveOn input))
                ( case Decision.decisionStatus d of
                    Decision.Proposed -> NodeDraft
                    Decision.Confirmed -> NodeActive
                    Decision.Superseded successor reason ->
                        NodeSuperseded (entity (RefDecision successor)) (Just reason)
                    Decision.Withdrawn reason -> NodeWithdrawn reason
                )
                (decisionGaps d)
            where
                input = Decision.decisionInput d
        journalNodes e =
            summary
                (entity (RefJournal (Journal.entryId e)))
                (Journal.description e)
                (Just (Money JPY (Journal.debitTotal e)))
                (Just (Journal.accountingDate e))
                ( case Journal.entryStatus e of
                    Journal.Draft -> NodeDraft
                    Journal.Posted -> NodePosted
                )
                (journalGaps e)
                : [ summary
                        (entity (RefLine (LineId (Journal.entryId e) (Journal.lineNo line))))
                        (Journal.description e)
                        (Just (Money JPY (Journal.signedAmount line)))
                        (Just (Journal.accountingDate e))
                        ( case Journal.entryStatus e of
                            Journal.Draft -> NodeDraft
                            Journal.Posted -> NodePosted
                        )
                        []
                  | line <- Journal.journalLines e
                  ]
        clearingNode c =
            summary
                (entity (RefClearing (Clearing.clearingId c)))
                (fromMaybe (nodeLabel (entity (RefClearing (Clearing.clearingId c)))) (Clearing.memo c))
                ( Just
                    ( Money
                        JPY
                        (sum [minor (toMoney (Clearing.allocatedAmount a)) | a <- Clearing.allocationList c])
                    )
                )
                (Just (Clearing.appliedOn c))
                ( case Clearing.clearingStatus c of
                    Clearing.Active -> NodeActive
                    Clearing.Cancelled reason -> NodeCancelled reason
                )
                []
        reconciliationNode r =
            summary
                (entity (RefReconciliation (Reconciliation.reconciliationId r)))
                (nodeLabel (entity (RefReconciliation (Reconciliation.reconciliationId r))))
                Nothing
                Nothing
                ( case Reconciliation.reconciliationStatus r of
                    Reconciliation.ReconciliationDraft -> NodeDraft
                    Reconciliation.ReconciliationConfirmedStatus _ _ -> NodeActive
                    Reconciliation.ReconciliationSupersededStatus successor _ _ ->
                        NodeSuperseded (entity (RefReconciliation successor)) Nothing
                )
                []
        reportNodes r =
            summary
                (entity (RefReport (Report.finalizedId r)))
                (Report.reportTitle (Report.finalizedEdition r))
                Nothing
                (Report.approvedOn r)
                NodeActive
                []
                : [ summary
                        (FigureNode (FigureRef (Report.finalizedId r) (Report.figureKey f)))
                        (Report.figureLabel f)
                        (Just (Report.figureAmount f))
                        Nothing
                        NodeActive
                        []
                  | f <- flattenFigures (Report.statementFigures (Report.finalizedStatement r))
                  ]
        closeNode c =
            summary
                (entity (RefClose (Closing.closeId c)))
                (nodeLabel (entity (RefClose (Closing.closeId c))))
                Nothing
                Nothing
                ( case Closing.closeStatus c of
                    Closing.Active -> NodeActive
                    Closing.Reopened reason -> NodeReopened reason
                )
                []
        accountNodes a =
            summary
                (entity (RefAccount (Account.accountId a)))
                (Account.code a <> " " <> Account.name a)
                Nothing
                Nothing
                ( case Account.status a of
                    Account.Active -> NodeActive
                    Account.Inactive reason -> NodeInactive reason
                )
                []
                : [ summary
                        (entity (RefSubaccount (Account.subaccountId sub)))
                        (Account.subaccountName sub)
                        Nothing
                        Nothing
                        ( case Account.subaccountStatus sub of
                            Account.Active -> NodeActive
                            Account.Inactive reason -> NodeInactive reason
                        )
                        []
                  | sub <- Map.elems (Account.subaccountsOf a)
                  ]
        resourceNode r =
            summary
                (entity (RefResource (Asset.resourceId r)))
                (Asset.resourceName (Asset.resourceInput r))
                Nothing
                (Just (Asset.acquiredOn (Asset.resourceInput r)))
                NodeActive
                []
        importNode b =
            summary
                (entity (RefImport (Ingestion.importId b)))
                (nodeLabel (entity (RefImport (Ingestion.importId b))))
                Nothing
                Nothing
                NodeActive
                []
        officeNode o =
            summary
                (entity (RefOffice (Office.officeId o)))
                (Office.officeName (Office.officeContent o))
                Nothing
                Nothing
                NodeActive
                []
        counterpartyNode c =
            summary
                (entity (RefCounterparty (Counterparty.counterpartyId c)))
                (Counterparty.counterpartyName (Counterparty.counterpartyContent c))
                Nothing
                Nothing
                ( case Counterparty.counterpartyStatus c of
                    Counterparty.Active -> NodeActive
                    Counterparty.Inactive reason -> NodeInactive reason
                )
                []
        templateNode t =
            summary
                (TemplateNodeRef (JournalTemplate.journalTemplateId t))
                (JournalTemplate.jtName (JournalTemplate.journalTemplateContent t))
                Nothing
                Nothing
                ( case JournalTemplate.journalTemplateStatus t of
                    JournalTemplate.Active -> NodeActive
                    JournalTemplate.Inactive reason -> NodeInactive reason
                )
                []
        assessmentNode a =
            summary
                (entity (RefAssessment (Assessment.assessmentId a)))
                (nodeLabel (entity (RefAssessment (Assessment.assessmentId a))))
                Nothing
                (Just (Assessment.assessmentDay a))
                ( case Assessment.assessmentStatus a of
                    Assessment.Proposed -> NodeDraft
                    Assessment.Confirmed -> NodeActive
                    Assessment.Withdrawn reason -> NodeWithdrawn reason
                    Assessment.Superseded successor reason ->
                        NodeSuperseded (entity (RefAssessment successor)) (Just reason)
                )
                []


journalGaps :: Journal.JournalEntry -> [Gap]
journalGaps entry = case Journal.origin entry of
    Journal.FromDecisions _ -> []
    Journal.CorrectionOf _ _ _ -> []
    Journal.AdjustmentOf _ _ -> []
    _ -> [NoDecision]


decisionGaps :: Decision.AccountingDecision -> [Gap]
decisionGaps decision =
    [NoFact | null subjects || all (not . isFact) subjects]
        <> [NoPolicy | not (isJust (Decision.decisionPolicy decision))]
        <> [ NoCalculation
           | Decision.inputKind (Decision.decisionInput decision)
                `elem` [Decision.Measurement, Decision.Estimate]
           , not (isJust (Decision.inputCalculation (Decision.decisionInput decision)))
           ]
    where
        subjects = toList (Decision.inputSubjects (Decision.decisionInput decision))
        isFact = \case
            RefFact _ -> True
            _ -> False


{- | 対象の証憑の状態を不足として示す。証憑がある場合は不足にしない
（原本の確認状態は証憑ノード側の 'evidenceFileGaps' で示す）。
-}
subjectEvidenceGaps :: BookState -> EntityRef -> [Gap]
subjectEvidenceGaps state subject =
    case Evidence.deriveSubjectEvidenceStatus subject (bookEvidence state) of
        Evidence.Evidenced _ -> []
        Evidence.Waived kind reason -> [EvidenceWaived kind reason]
        Evidence.NoEvidence -> [EvidenceMissing]
        Evidence.EvidenceNotApplicable -> []


{- | 原本の確認状態。検証の記録から判断し、確認していないことを
確認済みのように見せない。所在がなければ未確認とする。
-}
evidenceFileGaps :: BookState -> Evidence.EvidenceId -> [Gap]
evidenceFileGaps state evidenceId =
    let
        locations = Storage.findActiveLocationsOf evidenceId (bookStorage state)
        verifications = concatMap Storage.locationVerifications locations
        hashResults =
            [ Storage.verificationResult v
            | v <- verifications
            , Storage.verificationKind v == Storage.ContentHashVerified
            ]
        latestAvailability =
            listToMaybe
                [ Storage.observedAvailability o
                | l <- locations
                , Just o <- [Storage.currentObservation l]
                ]
    in
        if any isHashMismatch hashResults
            then [EvidenceFileAltered]
            else
                if any isObjectNotFound hashResults || latestAvailability == Just Storage.Missing
                    then [EvidenceFileMissing]
                    else
                        if Storage.Passed `elem` hashResults
                            then []
                            else [EvidenceNotChecked]
    where
        isHashMismatch = \case
            Storage.Failed Storage.HashMismatch -> True
            _ -> False
        isObjectNotFound = \case
            Storage.Failed Storage.ObjectNotFound -> True
            _ -> False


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
            | depth <= 0 || isSharedMaster ref = (TraceNode (summaryOf ref) [], Set.insert ref seen)
            | otherwise =
                let
                    seen' = Set.insert ref seen
                    neighbours =
                        sortOn (\(edge, neighbour) -> (edgeRelation edge, neighbour, edgeAmount edge)) $
                            [ (edge, neighbour)
                            | (edge, neighbour) <- Map.findWithDefault [] ref adjacency
                            , traversable edge ref
                            , Just (edgeKey edge) /= cameFrom
                            , relationAllowed edge
                            , kindAllowed neighbour
                            , dateAllowed edge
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
        traversable edge ref = case graphDirection query of
            Both -> True
            Upstream -> edgeFrom edge == ref || edgeRelation edge == RelatedTo
            Downstream -> edgeTo edge == ref || edgeRelation edge == RelatedTo
        -- 多くの記録が共有するマスタ（方針・科目など）は、起点でなければ示すだけで先へ辿らない。
        -- 辿ると、同じ方針や科目を使う無関係な記録へ広がる（設計書 6.13・11.2。起点にすれば、使う記録を辿れる）
        isSharedMaster ref = ref /= graphRoot query && nodeKindOf ref `elem` sharedMasterKinds
        relationAllowed edge = maybe True (Set.member (edgeRelation edge)) (graphRelations query)
        kindAllowed neighbour = maybe True (Set.member (nodeKindOf neighbour)) (graphEntityKinds query)
        dateAllowed edge = case graphDateRange query of
            Nothing -> True
            Just range -> maybe False (containsDay range) (edgeEffectiveOn edge)


{- | 指定時点に見える関係か。記録軸では指定 Tx までに記録された関係だけを示し、
その時点で終了していなかった関係は有効として扱う（終了 Tx は探索側で伏せるのではなく、
関係自体は残す。現在の取消関係を過去にあったように見せないための判定は記録 Tx で行う）。
会計日軸では適用日が指定日より後の関係を除く。適用日のない関係は除かない。
-}
edgeVisibleAt :: AsOf -> TraceProjection -> Edge -> Bool
edgeVisibleAt asOf projection = case asOf of
    Current -> const True
    AccountingDay day -> maybe True (<= day) . edgeEffectiveOn
    RecordedTx target -> \edge -> case edgeRecordedIn edge of
        Just recorded -> txPosition (txRefId recorded) <= txPosition target
        Nothing -> False
    RecordedTime cutoff -> maybe False ((<= cutoff) . txRefRecordedAt) . edgeRecordedIn
    where
        -- 関係ごとに Tx の列を探さない（関係の数 × Tx の数にしない）
        positions = Map.fromList [(txRefId ref, i) | (i, ref) <- zip [0 :: Int ..] (projTxOrder projection)]
        txPosition tx = Map.findWithDefault (Map.size positions) tx positions


-- 由来 -----------------------------------------------------------------------

data Provenance = Provenance {
    provenancePath :: [NodeRef]
    , provenanceEdges :: [Edge]
    , provenanceGaps :: [Gap]
    }
    deriving stock (Eq, Show)


{- | 標準の連鎖「表示行 → 明細 → 仕訳 → 判断 → 事実 → 観測情報・証憑」を辿る。
経路が途切れる箇所は 'Gap' として明示する（AC-030）。
-}
provenance :: TraceProjection -> NodeRef -> Provenance
provenance projection root =
    let
        (path, edges) = walk root Set.empty
        gaps =
            nubOrd $
                concatMap summaryGaps (mapMaybe (nodeSummary projection) path)
                    <> [DanglingReferenceGap root | not (isJust (nodeSummary projection root))]
    in
        Provenance path edges gaps
    where
        walk ref seen
            | ref `Set.member` seen = ([], [])
            | otherwise = case nextStep ref of
                Nothing -> ([ref], [])
                Just (edge, next) ->
                    let
                        (restPath, restEdges) = walk next (Set.insert ref seen)
                    in
                        (ref : restPath, edge : restEdges)
        -- 次の一歩：関係の優先順で、有効な関係を先に選ぶ
        nextStep ref =
            listToMaybe
                $ sortOn (\(edge, _) -> (not (edgeActive edge), relationPriority (edgeRelation edge)))
                $ [ (edge, edgeTo edge)
                  | edge <- edgesFrom projection ref
                  , edgeRelation edge
                        `elem` [ ContributesTo
                               , BelongsTo
                               , DerivedFrom
                               , Recognizes
                               , Measures
                               , EvidencedBy
                               , ObservedFrom
                               , AppliesPolicy
                               ]
                  , not (isFigureBelongsTo edge)
                  ]
                    <> [ (edge, edgeFrom edge)
                       | edge <- edgesTo projection ref
                       , edgeRelation edge `elem` [Identifies, ContributesTo]
                       , nodeKindOf ref == FactNode || nodeKindOf ref == FigureNodeKind
                       ]
            where
                isFigureBelongsTo edge =
                    edgeRelation edge == BelongsTo && nodeKindOf (edgeFrom edge) == FigureNodeKind
        relationPriority = \case
            BelongsTo -> 0 :: Int
            DerivedFrom -> 1
            Recognizes -> 2
            Measures -> 2
            Identifies -> 3
            EvidencedBy -> 4
            ObservedFrom -> 5
            AppliesPolicy -> 6
            ContributesTo -> 0
            _ -> 9


-- 完全性 ---------------------------------------------------------------------

data TraceProblem
    = DanglingReference Edge
    | SelfReference Edge
    | CyclicRelation RelationKind [NodeRef]
    deriving stock (Eq, Show)


{- | 参照先の欠落（FR-TRC-006）と、循環を禁止する関係の自己参照・循環（FR-TRC-007）。
'RelatedTo' は対称関係であり循環の概念を持たない。
-}
traceProblems :: TraceProjection -> [TraceProblem]
traceProblems projection =
    dangling <> selfReferences <> cycles
    where
        edges = projEdges projection
        dangling =
            [ DanglingReference edge
            | edge <- edges
            , missing (edgeFrom edge) || missing (edgeTo edge)
            ]
        missing ref = case nodeSummary projection ref of
            Just summary -> summaryStatus summary == NodeMissing
            Nothing -> True
        selfReferences =
            [ SelfReference edge
            | edge <- edges
            , edgeFrom edge == edgeTo edge
            , edgeRelation edge `elem` acyclicRelations
            ]
        cycles =
            [ CyclicRelation relation (sortOn id nodes)
            | relation <- acyclicRelations
            , let
                relationEdges = [e | e <- edges, edgeRelation e == relation, edgeFrom e /= edgeTo e]
                graph =
                    [ (ref, ref, [edgeTo e | e <- relationEdges, edgeFrom e == ref])
                    | ref <- Set.toList (Set.fromList (concatMap (\e -> [edgeFrom e, edgeTo e]) relationEdges))
                    ]
            , scc <- stronglyConnComp graph
            , nodes <- case scc of
                CyclicSCC ns -> [ns]
                AcyclicSCC _ -> []
            ]
        acyclicRelations = [Reverses, Corrects, Supersedes, DerivedFrom, Allocates, Settles, Modifies]
