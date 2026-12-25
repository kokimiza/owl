-- | 記録の読み取り：証憑・取込・事実・判断・仕訳
module Query.TracePart.Record
    ( changedEvidence
    , unregisteredSuccessors
    , changedEvidenceLinks
    , changedObservations
    , changedImports
    , changedFacts
    , changedFactLinks
    , changedPolicies
    , changedDecisions
    , changedEntries
    )
where

import Data.Maybe (isNothing)

import Domain.Book (bookDecisions, bookEvidence, bookFacts, bookIngestion, bookLedger, bookPolicies)
import Domain.Shared.Reads (Reads)
import Query.TracePart.Scope
import Query.TracePart.Source

import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Fact qualified as Fact
import Domain.Ingestion qualified as Ingestion
import Domain.Ledger.Journal qualified as Journal
import Domain.Policy qualified as Policy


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
