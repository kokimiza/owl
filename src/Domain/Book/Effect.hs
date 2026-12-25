-- | 各集約の判断の結果を、帳簿のイベントと失敗に包む。
module Domain.Book.Effect
    ( candidateError
    , decisionEvent
    , ingestionEvent
    , assetEvent
    , closingEvent
    )
where

import Domain.Book.Command
import Domain.Event

import Domain.Asset qualified as Asset
import Domain.Closing qualified as Closing
import Domain.Contract.SettlementService qualified as SettlementService
import Domain.Decision qualified as Decision
import Domain.Ingestion qualified as Ingestion


candidateError :: SettlementService.CandidateError -> BookError
candidateError = \case
    SettlementService.CandidateContractError e -> BookContractError e
    SettlementService.CandidateJournalError e -> BookJournalError e


decisionEvent :: Decision.DecisionEffect -> DomainEvent
decisionEvent = \case
    Decision.DecisionChanged event -> DecisionEvent event
    Decision.DecisionJournal event -> JournalEvent event


ingestionEvent :: Ingestion.IngestionEffect -> DomainEvent
ingestionEvent = \case
    Ingestion.IngestionChanged event -> IngestionEvent event
    Ingestion.IngestionEvidence event -> EvidenceEvent event


assetEvent :: Asset.AssetEffect -> DomainEvent
assetEvent = \case
    Asset.AssetChanged event -> AssetEvent event
    Asset.AssetDecisionEffect effect -> decisionEvent effect


closingEvent :: Closing.ClosingEffect -> DomainEvent
closingEvent = \case
    Closing.ClosingChanged event -> ClosingEvent event
    Closing.ClosingReport event -> ReportEvent event
    Closing.ClosingPeriod event -> PeriodEvent event
