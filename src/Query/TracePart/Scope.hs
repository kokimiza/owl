-- | 状態の部分と、変わった記録の範囲
module Query.TracePart.Scope
    ( Part (..)
    , allParts
    , ItemScope (..)
    , everything
    , narrowedTo
    )
where

import Data.Set (Set)

import Data.Set qualified as Set

import Domain.Shared.Id (Id, Kind (..), LineId, PolicyRef)

import Domain.Asset qualified as Asset
import Domain.Clearing qualified as Clearing
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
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
    , scopeContributors :: Maybe (Set LineId)
    -- ^ 報告書の行への寄与を見る明細。寄与は報告書の中で最も数が多く、1 件の照会に要るのは少しの明細の分だけである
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
        , scopeContributors = Nothing
        }


-- | 二つの範囲の共通部分。
narrowedTo :: ItemScope -> ItemScope -> ItemScope
narrowedTo a b =
    ItemScope {
        scopeEntries = both scopeEntries
        , scopeFacts = both scopeFacts
        , scopeFactLinks = both scopeFactLinks
        , scopeDecisions = both scopeDecisions
        , scopeReconciliations = both scopeReconciliations
        , scopeEvidence = both scopeEvidence
        , scopeEvidenceLinks = both scopeEvidenceLinks
        , scopeImports = both scopeImports
        , scopeObservations = both scopeObservations
        , scopePolicies = both scopePolicies
        , scopeClearings = both scopeClearings
        , scopeReports = both scopeReports
        , scopeResources = both scopeResources
        , scopeContributors = both scopeContributors
        }
    where
        both :: Ord k => (ItemScope -> Maybe (Set k)) -> Maybe (Set k)
        both keysOf = case (keysOf a, keysOf b) of
            (Just x, Just y) -> Just (Set.intersection x y)
            (Nothing, y) -> y
            (x, Nothing) -> x
