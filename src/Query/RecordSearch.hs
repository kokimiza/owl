{- | 読み取りモデル：記録の検索（@owl find@・各記録の一覧・@owl review@、設計書 11.2、UX-013・FR-DEC-007・FR-DEC-008）。

種類・日付・金額・科目・取引先・語のすべてに合う記録を、会計グラフの節点の要約から選ぶ。
条件を当てはめられない記録（例：科目を持たない証憑に科目の条件）は、合わないものとして除く。
-}
module Query.RecordSearch
    ( RecordFilter (..)
    , anyRecord
    , searchableKinds
    , findRecords
    , ReviewReason (..)
    , reviewItems
    )
where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Domain.Book
import Domain.Book.Account (deriveSubtree)
import Domain.Shared.Id (Id, Kind (..))
import Domain.Shared.Money (minor)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))
import Query.Traceability

import Domain.Assessment qualified as Assessment
import Domain.Book.Account qualified as Account
import Domain.Clearing qualified as Clearing
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Master.JournalTemplate qualified as JournalTemplate
import Domain.Reconciliation qualified as Reconciliation


-- | 検索の条件。'Nothing' と空の種類は絞り込まない。
data RecordFilter = RecordFilter {
    filterKinds :: [NodeKind]
    , filterFrom :: Maybe Day
    , filterTo :: Maybe Day
    , filterAmount :: Maybe Integer
    , filterAccount :: Maybe Account.AccountId
    -- ^ 集計科目なら子孫の科目を含む
    , filterCounterparty :: Maybe (Id 'KCounterparty)
    , filterText :: Maybe Text
    }
    deriving stock (Eq, Show)


anyRecord :: RecordFilter
anyRecord = RecordFilter [] Nothing Nothing Nothing Nothing Nothing Nothing


-- | 種類を指定しないときに探す種類。明細と報告の行は親の記録で示し、欠けた参照を探すときだけ名指しする。
searchableKinds :: [NodeKind]
searchableKinds = [k | k <- [minBound .. maxBound], k `notElem` [LineNode, FigureNodeKind]]


-- | 条件のすべてに合う記録を、日付の順に（日付のない記録は先に）並べる。
findRecords :: RecordFilter -> TraceProjection -> [NodeSummary]
findRecords wanted projection =
    sortOn
        (\s -> (summaryDate s, summaryKind s, summaryRef s))
        (filter matches (Map.elems (projectionNodes projection)))
    where
        state = projectionState projection
        kinds = Set.fromList (if null (filterKinds wanted) then searchableKinds else filterKinds wanted)
        accounts = (`deriveSubtree` bookChart state) <$> filterAccount wanted
        matches s =
            summaryKind s `Set.member` kinds
                && maybe True (\from -> maybe False (>= from) (summaryDate s)) (filterFrom wanted)
                && maybe True (\to -> maybe False (<= to) (summaryDate s)) (filterTo wanted)
                && maybe True (\n -> (abs . minor <$> summaryAmount s) == Just (abs n)) (filterAmount wanted)
                && maybe True (not . Set.disjoint (accountsOf state (summaryRef s))) accounts
                && maybe True (`Set.member` counterpartiesOf state (summaryRef s)) (filterCounterparty wanted)
                && maybe True (`T.isInfixOf` T.toCaseFold (labelOf s)) needle
        needle = T.toCaseFold . T.strip <$> filterText wanted
        -- 判断は名前を持たないので、理由の文で探す
        labelOf s = case (summaryLabel s, summaryRef s) of
            (NamedLabel label, _) -> label
            (DecisionLabel _ _, EntityNode (RefDecision i))
                | Just d <- Decision.findDecision i (bookDecisions state)
                , Decision.StatedReason reason <- Decision.decisionReason d ->
                    reasonToText reason
            _ -> mempty


accountsOf :: BookState -> NodeRef -> Set Account.AccountId
accountsOf state = \case
    EntityNode ref -> Set.fromList case ref of
        RefAccount i -> [i]
        RefSubaccount i ->
            [ Account.accountId a
            | a <- Account.findAllAccounts (bookChart state)
            , i `Map.member` Account.subaccountsOf a
            ]
        RefJournal i ->
            maybe [] (map Journal.lineAccount . Journal.journalLines) (Journal.findEntry i (bookLedger state))
        RefLine i -> maybe [] (pure . Journal.lineAccount . snd) (Journal.findLineById i (bookLedger state))
        RefClearing i -> maybeToList (Clearing.clearingAccount <$> Clearing.findClearing i (bookClearing state))
        RefReconciliation i ->
            maybeToList
                ( Reconciliation.reconciliationAccount
                    <$> Reconciliation.findReconciliation i (bookReconciliation state)
                )
        RefImport i -> importAccount i
        RefObservation i ->
            maybe
                []
                (importAccount . Ingestion.observationBatch)
                (Ingestion.findObservation i (bookIngestion state))
        _ -> []
    TemplateNodeRef i ->
        Set.fromList
            [ JournalTemplate.tlAccount line
            | t <- maybeToList (JournalTemplate.findJournalTemplate i (bookJournalTemplates state))
            , line <- toList (JournalTemplate.jtLines (JournalTemplate.journalTemplateContent t))
            ]
    FigureNode _ -> Set.empty
    where
        importAccount i = maybeToList (Ingestion.batchAccount <$> Ingestion.findImport i (bookIngestion state))


counterpartiesOf :: BookState -> NodeRef -> Set (Id 'KCounterparty)
counterpartiesOf state = \case
    EntityNode ref -> Set.fromList case ref of
        RefCounterparty i -> [i]
        RefFact i -> maybe [] (maybeToList . Fact.counterparty . currentContent) (Fact.findFact i (bookFacts state))
        RefEvidence i ->
            maybe
                []
                (maybeToList . Evidence.evidenceCounterparty)
                (Evidence.findEvidence i (bookEvidence state))
        RefJournal i ->
            maybe
                []
                (concatMap (maybeToList . Journal.lineCounterparty) . Journal.journalLines)
                (Journal.findEntry i (bookLedger state))
        RefLine i ->
            maybe [] (maybeToList . Journal.lineCounterparty . snd) (Journal.findLineById i (bookLedger state))
        _ -> []
    _ -> Set.empty
    where
        currentContent = Fact.revisionContent . Fact.currentRevision


-- | 確かめるべき理由。並びは確かめる順（前のものが決まらないと後のものを決められない）。
data ReviewReason
    = -- | 下書きの経済的事実
      DraftFactReason
    | -- | 提案中の会計判断
      ProposedDecisionReason
    | -- | 提案中の会計上の評価
      ProposedAssessmentReason
    | -- | 前提の事実・評価が変わった判断（FR-DEC-008）
      StaleDecisionReason
    | -- | 前提の誤謬の評価が変わった重要性の評価
      StaleAssessmentReason
    | -- | 転記していない仕訳
      DraftJournalReason
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 未確定の事項と、その理由（@owl review@、設計書 7.2）。
reviewItems :: BookState -> [(ReviewReason, NodeRef)]
reviewItems state =
    concat
        [ [ (DraftFactReason, EntityNode (RefFact (Fact.factId f)))
          | f <- Fact.allFacts facts
          , Fact.factStatus f == Fact.Draft
          ]
        , [ (ProposedDecisionReason, EntityNode (RefDecision (Decision.decisionId d)))
          | d <- Decision.allDecisions decisions
          , Decision.decisionStatus d == Decision.Proposed
          ]
        , [ (ProposedAssessmentReason, EntityNode (RefAssessment (Assessment.assessmentId a)))
          | a <- Assessment.allAssessments assessments
          , Assessment.assessmentStatus a == Assessment.Proposed
          ]
        , [ (StaleDecisionReason, EntityNode (RefDecision i))
          | i <-
                nubOrd
                    (map fst (Decision.staleDecisions facts (Assessment.isConfirmedError assessments) decisions))
          ]
        , [ (StaleAssessmentReason, EntityNode (RefAssessment i))
          | i <- Assessment.staleMateriality assessments
          ]
        , [ (DraftJournalReason, EntityNode (RefJournal (Journal.entryId e)))
          | e <- Journal.findDraftEntries (bookLedger state)
          ]
        ]
    where
        facts = bookFacts state
        decisions = bookDecisions state
        assessments = bookAssessments state
