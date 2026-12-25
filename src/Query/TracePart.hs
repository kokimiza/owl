{- | 会計グラフの射影が読む状態の部分と、Tx が変えた範囲（設計書 6.13.1）。

関係・ノードのグループは帳簿の状態（'BookState'）を受け取らず、ここの読み取り（'Reads'）で頼んだ記録だけを受け取る。
グループが読む部分の一覧は、読み取りそのものから取り出す（'groupOf'）。宣言を別に書かないので、漏れない。
'Source' の構成子は公開しない。部分の名前と、状態からの取り出し方の対応は、このモジュールの 'Source' の値だけが持つ。
-}
module Query.TracePart
    ( -- * 部分
      Part (..)
    , allParts
    , Source
    , Group
    , groupOf
    , groupParts
    , buildGroup

      -- * 変えた範囲
    , ItemScope
    , everything
    , changesOf
    , partsChangedBy

      -- * 範囲の中の記録
    , changedEvidence
    , unregisteredSuccessors
    , changedEvidenceLinks
    , changedObservations
    , changedImports
    , changedFacts
    , changedFactLinks
    , changedPolicies
    , changedDecisions
    , changedEntries
    , changedClearings
    , changedReconciliations
    , allReconciliations
    , PairedLine (..)
    , changedPairs
    , changedReports
    , changedResources
    , allCloses
    , allAssessments
    , allAccounts
    , allOffices
    , allCounterparties
    , allTemplates
    )
where

import Data.Functor.Identity (Identity (..))
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set (Set)

import Data.Set qualified as Set

import Domain.Book
    ( BookState
    , bookAssessments
    , bookAssets
    , bookChart
    , bookClearing
    , bookClosings
    , bookCounterparties
    , bookDecisions
    , bookEvidence
    , bookFacts
    , bookIngestion
    , bookJournalTemplates
    , bookLedger
    , bookOffices
    , bookPolicies
    , bookReconciliation
    , bookReports
    )
import Domain.Event (DomainEvent (..))
import Domain.Shared.DateRange (containsDay)
import Domain.Shared.Id (Id, Kind (..), LineId (..), PolicyRef)
import Domain.Shared.Money (Money, toMoney)
import Domain.Shared.Reads (Reads, inputsOf, reading, runReads)

import Domain.Assessment qualified as Assessment
import Domain.Asset qualified as Asset
import Domain.Book.Account qualified as Account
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


-- 部分 -----------------------------------------------------------------------

{- | 状態の部分。関係とノードのグループが読むもの（'Query.Traceability'）。
イベントの文脈は、それぞれ一つの部分だけを変える（'BookState.applyEvent'）。
-}
data Part
    = PartEvidence
    | PartIngestion
    | PartFacts
    | PartPolicies
    | PartDecisions
    | PartLedger
    | PartClearing
    | PartReconciliation
    | PartReports
    | PartClosings
    | PartAssets
    | PartAssessments
    | PartChart
    | PartOffices
    | PartCounterparties
    | PartTemplates
    deriving stock (Bounded, Enum, Eq, Ord, Show)


allParts :: Set Part
allParts = Set.fromList [minBound .. maxBound]


{- | 状態の部分と、その取り出し方。Tx が変えた範囲（'ItemScope'）は、読み取りの引数にせず、ここで受け取る。
グループが範囲によらない値になるので、読む部分の一覧は一度だけ求めればよい（Tx ごとに求め直さない）。
-}
data Source v = Source Part (ItemScope -> BookState -> v)


-- | 関係・ノードのグループと、それが読む部分。
data Group a = Group {
    groupParts :: Set Part
    , groupReads :: Reads Source [a]
    }


-- | 読む部分は、読み取りそのものから取り出す。
groupOf :: Reads Source [a] -> Group a
groupOf reads' = Group (inputsOf (\(Source part _) -> Set.singleton part) reads') reads'


-- | 範囲の中の記録だけを渡して、グループを作る。
buildGroup :: ItemScope -> BookState -> Group a -> [a]
buildGroup scope state = runIdentity . runReads (\(Source _ select) -> Identity (select scope state)) . groupReads


-- 変えた範囲 ------------------------------------------------------------------

{- | グループが作る範囲。'Nothing' はすべて、'Just' はその識別子のものだけ。取引とともに件数が増えるものは、
Tx が変えたものだけを作り直す（部分ごと作り直すと、件数の二乗の時間がかかる。設計書 12.4）。ここにないグループ
（締め・評価・科目・事業所・取引先・ひな形）は部分ごと作り直す。
-}
data ItemScope = ItemScope {
    scopeEntries :: Maybe (Set Journal.EntryId)
    , scopeFacts :: Maybe (Set Fact.FactId)
    , scopeFactLinks :: Maybe (Set (Id 'KLink))
    , scopeDecisions :: Maybe (Set Decision.DecisionId)
    , scopeReconciliations :: Maybe (Set Reconciliation.ReconciliationId)
    -- ^ 照合の始まり・確定は、置き換えた照合の状態も変えるので、すべて（'Nothing'）とする
    , scopeEvidence :: Maybe (Set Evidence.EvidenceId)
    , scopeEvidenceLinks :: Maybe (Set Evidence.LinkId)
    , scopeImports :: Maybe (Set Ingestion.ImportId)
    , scopeObservations :: Maybe (Set Ingestion.ObservationId)
    , scopePolicies :: Maybe (Set PolicyRef)
    , scopeClearings :: Maybe (Set Clearing.ClearingId)
    , scopeReports :: Maybe (Set Report.ReportId)
    , scopeResources :: Maybe (Set Asset.ResourceId)
    }


everything :: ItemScope
everything =
    ItemScope {
        scopeEntries = Nothing
        , scopeFacts = Nothing
        , scopeFactLinks = Nothing
        , scopeDecisions = Nothing
        , scopeReconciliations = Nothing
        , scopeEvidence = Nothing
        , scopeEvidenceLinks = Nothing
        , scopeImports = Nothing
        , scopeObservations = Nothing
        , scopePolicies = Nothing
        , scopeClearings = Nothing
        , scopeReports = Nothing
        , scopeResources = Nothing
        }


{- | Tx のイベントが変えた状態の部分と、その中で変わったものの範囲（@after@ は Tx を反映した後の状態）。
イベントは、それぞれ識別子の示すものだけを変える。取消・訂正の確定は、元の仕訳も変える（'Journal.applyEvent'）。
-}
changesOf :: BookState -> [DomainEvent] -> (Set Part, ItemScope)
changesOf after events =
    ( foldMap partsChangedBy events
    , ItemScope {
        scopeEntries = only [i | JournalEvent e <- events, i <- entriesOf e]
        , scopeFacts = only [i | FactEvent e <- events, i <- factsOf e]
        , scopeFactLinks = only [i | FactEvent e <- events, i <- linksOf e]
        , scopeDecisions = only [i | DecisionEvent e <- events, i <- decisionsOf e]
        , scopeReconciliations =
            Set.fromList . concat <$> traverse reconciliationsOf [e | ReconciliationEvent e <- events]
        , scopeEvidence = only [i | EvidenceEvent e <- events, i <- evidenceOf e]
        , scopeEvidenceLinks = only [i | EvidenceEvent e <- events, i <- evidenceLinksOf e]
        , scopeImports =
            only [Ingestion.importId batch | IngestionEvent (Ingestion.StatementImported batch _) <- events]
        , scopeObservations = only [i | IngestionEvent e <- events, i <- observationsOf e]
        , scopePolicies = only [Policy.versionRef v | PolicyEvent (Policy.PolicyVersionAdopted v) <- events]
        , scopeClearings = only [clearingOf e | ClearingEvent e <- events]
        , scopeReports = only [reportOf e | ReportEvent e <- events]
        , scopeResources = only [i | AssetEvent e <- events, i <- resourcesOf e]
        }
    )
    where
        only :: Ord k => [k] -> Maybe (Set k)
        only = Just . Set.fromList
        entriesOf = \case
            Journal.JournalDrafted e -> [Journal.entryId e]
            Journal.JournalDraftEdited e -> [Journal.entryId e]
            Journal.JournalDraftDiscarded i -> [i]
            Journal.JournalPosted i -> i : original i
        original i = case Journal.origin <$> Journal.findEntry i (bookLedger after) of
            Just (Journal.ReversalOf target _) -> [target]
            Just (Journal.ScheduledReversalOf target) -> [target]
            Just (Journal.CorrectionOf target _ _) -> [target]
            Just (Journal.AdjustmentOf _ _) -> []
            Just (Journal.FromDecisions _) -> []
            Just (Journal.Manual _) -> []
            Just (Journal.OpeningBalance _) -> []
            Just (Journal.FromRecurrence _) -> []
            Just (Journal.FromAllocation _ _) -> []
            Just (Journal.FromSchedule _ _) -> []
            Nothing -> []
        factsOf = \case
            Fact.FactRecorded f -> [Fact.factId f]
            Fact.DraftFactEdited i _ -> [i]
            Fact.DraftFactDiscarded i -> [i]
            Fact.FactConfirmed i -> [i]
            Fact.FactRevised i _ -> [i]
            Fact.FactRetracted i _ _ -> [i]
            Fact.FactsLinked _ -> []
            Fact.FactLinkRevoked _ _ -> []
        linksOf = \case
            Fact.FactsLinked link -> [Fact.factLinkId link]
            Fact.FactLinkRevoked i _ -> [i]
            _ -> []
        reconciliationsOf = \case
            Reconciliation.ItemsPaired i _ -> Just [i]
            Reconciliation.ItemsUnpaired i _ _ -> Just [i]
            Reconciliation.DifferenceJustified i _ -> Just [i]
            Reconciliation.ReconciliationStarted _ -> Nothing
            Reconciliation.ReconciliationConfirmed {} -> Nothing
        decisionsOf = \case
            Decision.DecisionProposed d -> [Decision.decisionId d]
            Decision.DecisionConfirmed i -> [i]
            Decision.DecisionProposalWithdrawn i _ -> [i]
            Decision.DecisionSuperseded i successor _ -> [i, successor]
        -- 差し替えの先がまだ登録されていないことがあるので、元の証憑のノードが先のノードも作る（'stateNodeGroups'）
        evidenceOf = \case
            Evidence.EvidenceAcquired e -> [Evidence.evidenceId e]
            Evidence.DocumentFieldsExtracted i _ -> [i]
            Evidence.DocumentFieldsConfirmed i _ -> [i]
            Evidence.EvidenceSuperseded i _ _ -> [i]
            Evidence.EvidenceWithdrawn i _ -> [i]
            Evidence.EvidenceCounterpartyChanged i _ _ -> [i]
            Evidence.EvidenceLinked _ -> []
            Evidence.EvidenceUnlinked _ _ -> []
            Evidence.EvidenceWaived _ -> []
            Evidence.EvidenceWaiverRevoked _ _ -> []
        evidenceLinksOf = \case
            Evidence.EvidenceLinked link -> [Evidence.linkId link]
            Evidence.EvidenceUnlinked i _ -> [i]
            _ -> []
        observationsOf = \case
            Ingestion.ImportProfileDefined _ _ -> []
            Ingestion.StatementImported _ observations -> map Ingestion.observationId observations
            Ingestion.ObservationIdentified i _ _ _ -> [i]
            Ingestion.MatchCandidateRejected i _ _ -> [i]
            Ingestion.ObservationMarkedDuplicate i _ _ -> [i]
            Ingestion.ObservationIgnored i _ -> [i]
            Ingestion.ObservationUnresolved i _ -> [i]
        clearingOf = \case
            Clearing.ClearingRecorded c -> Clearing.clearingId c
            Clearing.ClearingCancelled i _ -> i
        reportOf = \case
            Report.ReportFinalized saved -> Report.finalizedId saved
            Report.ReportApproved i _ -> i
            Report.ReportIssued i _ -> i
        -- 評価（見積り・処分）は、資産のグループが読まない（資産そのものは変わらない）
        resourcesOf = \case
            Asset.ResourceRegistered resource -> [Asset.resourceId resource]
            Asset.ResourceMadeAvailable i _ _ -> [i]
            Asset.AssetValuationEstablished _ -> []
            Asset.AssetEstimateRevised _ _ -> []
            Asset.AssetDisposed _ _ -> []


{- | イベントが変える状態の部分。どのグループも読まない文脈は何も変えないので、何も作り直さない。
文脈が増えたら、どちらかをここで決める（既定の分岐を置かない）。
-}
partsChangedBy :: DomainEvent -> Set Part
partsChangedBy = \case
    EvidenceEvent _ -> Set.singleton PartEvidence
    IngestionEvent _ -> Set.singleton PartIngestion
    FactEvent _ -> Set.singleton PartFacts
    PolicyEvent _ -> Set.singleton PartPolicies
    DecisionEvent _ -> Set.singleton PartDecisions
    JournalEvent _ -> Set.singleton PartLedger
    ClearingEvent _ -> Set.singleton PartClearing
    ReconciliationEvent _ -> Set.singleton PartReconciliation
    ReportEvent _ -> Set.singleton PartReports
    ClosingEvent _ -> Set.singleton PartClosings
    AssetEvent _ -> Set.singleton PartAssets
    AssessmentEvent _ -> Set.singleton PartAssessments
    AccountEvent _ -> Set.singleton PartChart
    OfficeEvent _ -> Set.singleton PartOffices
    CounterpartyEvent _ -> Set.singleton PartCounterparties
    JournalTemplateEvent _ -> Set.singleton PartTemplates
    PeriodEvent _ -> Set.empty
    BookEvent _ -> Set.empty
    LegalRuleEvent _ -> Set.empty
    ContractEvent _ -> Set.empty
    DeadlineEvent _ -> Set.empty
    TaxpayerEvent _ -> Set.empty
    PreservationEvent _ -> Set.empty
    StorageEvent _ -> Set.empty
    TaxEvent _ -> Set.empty
    RedactionEvent _ -> Set.empty
    MembershipEvent _ -> Set.empty
    ActorEvent _ -> Set.empty
    ManagementEvent _ -> Set.empty
    AgentEvent _ -> Set.empty
    TaxReturnEvent _ -> Set.empty
    ProductionProjectEvent _ -> Set.empty
    RoyaltyEvent _ -> Set.empty
    LabelEvent _ -> Set.empty
    LifecycleEvent _ -> Set.empty


-- 範囲の中の記録 --------------------------------------------------------------

-- | 部分の全体を読む。
whole :: Part -> (BookState -> v) -> Reads Source v
whole part select = reading (Source part (const select))


-- | 範囲の中のものを読む。すべてなら @every@、識別子の集合なら @find@ で引けたものだけ。
scoped
    :: Part
    -> (BookState -> s)
    -> (ItemScope -> Maybe (Set k))
    -> (k -> s -> Maybe a)
    -> (s -> [a])
    -> Reads Source [a]
scoped part select keysOf find every = reading (Source part records)
    where
        records scope state = case keysOf scope of
            Nothing -> every (select state)
            Just keys -> mapMaybe (`find` select state) (Set.toList keys)


changedEvidence :: Reads Source [Evidence.Evidence]
changedEvidence = scoped PartEvidence bookEvidence scopeEvidence Evidence.findEvidence Evidence.findAllEvidence


-- | 差し替えの先として示されたが、まだ登録されていない証憑。
unregisteredSuccessors :: Reads Source [Evidence.EvidenceId]
unregisteredSuccessors = unregistered <$> whole PartEvidence bookEvidence <*> changedEvidence
    where
        unregistered state replaced =
            [ successor
            | e <- replaced
            , Evidence.Superseded successor _ <- [Evidence.evidenceStatus e]
            , isNothing (Evidence.findEvidence successor state)
            ]


changedEvidenceLinks :: Reads Source [Evidence.EvidenceLink]
changedEvidenceLinks = scoped PartEvidence bookEvidence scopeEvidenceLinks Evidence.findLink Evidence.findAllLinks


changedObservations :: Reads Source [Ingestion.Observation]
changedObservations =
    scoped
        PartIngestion
        bookIngestion
        scopeObservations
        Ingestion.findObservation
        Ingestion.allObservations


changedImports :: Reads Source [Ingestion.ImportBatch]
changedImports = scoped PartIngestion bookIngestion scopeImports Ingestion.findImport Ingestion.allImports


changedFacts :: Reads Source [Fact.BusinessEvent]
changedFacts = scoped PartFacts bookFacts scopeFacts Fact.findFact Fact.allFacts


changedFactLinks :: Reads Source [Fact.FactLink]
changedFactLinks = scoped PartFacts bookFacts scopeFactLinks Fact.findFactLink Fact.allFactLinks


changedPolicies :: Reads Source [Policy.PolicyVersion]
changedPolicies = scoped PartPolicies bookPolicies scopePolicies Policy.findPolicyVersion Policy.allPolicyVersions


changedDecisions :: Reads Source [Decision.AccountingDecision]
changedDecisions = scoped PartDecisions bookDecisions scopeDecisions Decision.findDecision Decision.allDecisions


changedEntries :: Reads Source [Journal.JournalEntry]
changedEntries = scoped PartLedger bookLedger scopeEntries Journal.findEntry allEntries
    where
        allEntries state = Journal.findPostedEntries state <> Journal.findDraftEntries state


changedClearings :: Reads Source [Clearing.Clearing]
changedClearings = scoped PartClearing bookClearing scopeClearings Clearing.findClearing Clearing.findAllClearings


changedReconciliations :: Reads Source [Reconciliation.Reconciliation]
changedReconciliations =
    scoped
        PartReconciliation
        bookReconciliation
        scopeReconciliations
        Reconciliation.findReconciliation
        Reconciliation.allReconciliations


allReconciliations :: Reads Source [Reconciliation.Reconciliation]
allReconciliations = Reconciliation.allReconciliations <$> whole PartReconciliation bookReconciliation


-- | 照合の組と、組にした明細の金額（明細がなければ 'Nothing'）。
data PairedLine = PairedLine {
    pairedIn :: Reconciliation.Reconciliation
    , pairedBy :: Reconciliation.Pair
    , pairedAmount :: Maybe Money
    }


{- | 照合が変わった Tx ではその照合のすべての組を、仕訳だけが変わった Tx では、その仕訳の明細の組だけを返す
（すべての照合を毎回たどらない）。組にできる明細は照合の科目と期間の中のものだけ（'Reconciliation.validatePair'）
なので、仕訳の科目と会計日を含む照合だけを調べる。
-}
changedPairs :: Reads Source [PairedLine]
changedPairs =
    select
        <$> whole PartReconciliation bookReconciliation
        <*> changedReconciliations
        <*> whole PartLedger bookLedger
        -- すべてを作るときは、照合の側で作り終えている
        <*> reading (Source PartLedger \scope _ -> fromMaybe Set.empty (scopeEntries scope))
    where
        select state changedRecs entries touchedEntries =
            [paired rec pair | rec <- changedRecs, pair <- Reconciliation.reconciliationPairs rec]
                <> [ paired rec pair
                   | rec <- touchedByEntries
                   , pair <- Reconciliation.reconciliationPairs rec
                   , let
                        LineId entry _ = Reconciliation.pairLine pair
                   , entry `Set.member` touchedEntries
                   ]
            where
                paired rec pair =
                    PairedLine
                        rec
                        pair
                        (toMoney . Journal.lineAmount . snd <$> Journal.findLineById (Reconciliation.pairLine pair) entries)
                changedIds = Set.fromList (map Reconciliation.reconciliationId changedRecs)
                foundEntries = mapMaybe (`Journal.findEntry` entries) (Set.toList touchedEntries)
                touchedByEntries =
                    [ rec
                    | not (null foundEntries)
                    , rec <- Reconciliation.allReconciliations state
                    , Reconciliation.reconciliationId rec `Set.notMember` changedIds
                    , any (covers rec) foundEntries
                    ]
        covers rec entry =
            containsDay (Reconciliation.reconciliationCoverage rec) (Journal.accountingDate entry)
                && any
                    ((== Reconciliation.reconciliationAccount rec) . Journal.lineAccount)
                    (Journal.journalLines entry)


changedReports :: Reads Source [Report.FinalizedReport]
changedReports = scoped PartReports bookReports scopeReports Report.findReport Report.allReports


changedResources :: Reads Source [Asset.EconomicResource]
changedResources = scoped PartAssets bookAssets scopeResources Asset.findResource Asset.allResources


allCloses :: Reads Source [Closing.PeriodClose]
allCloses = Closing.allCloses <$> whole PartClosings bookClosings


allAssessments :: Reads Source [Assessment.Assessment]
allAssessments = Assessment.allAssessments <$> whole PartAssessments bookAssessments


allAccounts :: Reads Source [Account.Account]
allAccounts = Account.findAllAccounts <$> whole PartChart bookChart


allOffices :: Reads Source [Office.Office]
allOffices = Office.findAllOffices <$> whole PartOffices bookOffices


allCounterparties :: Reads Source [Counterparty.Counterparty]
allCounterparties = Counterparty.findAllCounterparties <$> whole PartCounterparties bookCounterparties


allTemplates :: Reads Source [JournalTemplate.JournalTemplate]
allTemplates = JournalTemplate.findAllJournalTemplates <$> whole PartTemplates bookJournalTemplates
