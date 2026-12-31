{- | 帳簿に記録されるドメインイベントの和（設計書 4.3, 付録C）。
永続化の単位であり、読み取りモデル（"Query"）はこの列だけから構築する。
-}
module Domain.Event
    ( DomainEvent (..)
    , touchedRecords
    , touchedRecordKinds
    , latestDay
    , isBookWide
    , actorsIn
    )
where

import Data.Data (Data, Proxy (..), TypeRep, cast, gmapQ, typeOf, typeRep, typeRepTyCon)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import GHC.Generics (Generic)

import Data.Map.Strict qualified as Map

import Domain.Actor.Registry (ActorEvent (..))
import Domain.AgentActor (AgentEvent)
import Domain.Assessment (AssessmentEvent)
import Domain.Asset (AssetEvent)
import Domain.Book.Account (AccountEvent)
import Domain.Book.Settings (BookEvent)
import Domain.Clearing.Clearing (ClearingEvent)
import Domain.Closing (ClosingEvent)
import Domain.Contract (ContractEvent)
import Domain.Deadline (DeadlineEvent)
import Domain.Decision (DecisionEvent)
import Domain.EntityLifecycle (LifecycleEvent)
import Domain.Evidence (EvidenceEvent)
import Domain.Fact (FactEvent)
import Domain.Ingestion (IngestionEvent)
import Domain.Label (LabelEvent)
import Domain.Ledger.JournalEntry (JournalEvent)
import Domain.LegalRule (LegalRuleEvent)
import Domain.Management (ManagementEvent)
import Domain.Master.Counterparty (CounterpartyEvent)
import Domain.Master.JournalTemplate (JournalTemplateEvent)
import Domain.Master.Office (OfficeEvent)
import Domain.Membership (MembershipEvent)
import Domain.Period.FiscalYear (PeriodEvent)
import Domain.Policy (PolicyEvent)
import Domain.Preservation (PreservationEvent)
import Domain.ProductionProject (ProductionProjectEvent)
import Domain.Reconciliation (ReconciliationEvent)
import Domain.Redaction (RedactionEvent)
import Domain.Reporting (ReportEvent)
import Domain.Royalty (RoyaltyEvent)
import Domain.Shared.Actor (Actor)
import Domain.Shared.Id (Id, Kind (KAccount, KFact))
import Domain.Storage (StorageEvent)
import Domain.Tax (TaxEvent)
import Domain.TaxReturn (TaxReturnEvent)
import Domain.Taxpayer (TaxpayerEvent)

import Domain.Assessment qualified as Assessment
import Domain.Decision qualified as Decision
import Domain.Evidence qualified as Evidence
import Domain.Ingestion qualified as Ingestion
import Domain.Preservation qualified as Preservation
import Domain.Reconciliation qualified as Reconciliation
import Domain.Storage qualified as Storage


data DomainEvent
    = AccountEvent AccountEvent
    | PeriodEvent PeriodEvent
    | JournalEvent JournalEvent
    | ClearingEvent ClearingEvent
    | EvidenceEvent EvidenceEvent
    | FactEvent FactEvent
    | PolicyEvent PolicyEvent
    | AssessmentEvent AssessmentEvent
    | LegalRuleEvent LegalRuleEvent
    | DecisionEvent DecisionEvent
    | IngestionEvent IngestionEvent
    | ReconciliationEvent ReconciliationEvent
    | AssetEvent AssetEvent
    | BookEvent BookEvent
    | ClosingEvent ClosingEvent
    | ReportEvent ReportEvent
    | OfficeEvent OfficeEvent
    | CounterpartyEvent CounterpartyEvent
    | JournalTemplateEvent JournalTemplateEvent
    | ContractEvent ContractEvent
    | DeadlineEvent DeadlineEvent
    | TaxpayerEvent TaxpayerEvent
    | PreservationEvent PreservationEvent
    | StorageEvent StorageEvent
    | TaxEvent TaxEvent
    | RedactionEvent RedactionEvent
    | MembershipEvent MembershipEvent
    | ActorEvent ActorEvent
    | ManagementEvent ManagementEvent
    | AgentEvent AgentEvent
    | TaxReturnEvent TaxReturnEvent
    | ProductionProjectEvent ProductionProjectEvent
    | RoyaltyEvent RoyaltyEvent
    | LabelEvent LabelEvent
    | LifecycleEvent LifecycleEvent
    deriving stock (Data, Eq, Generic, Show)


-- | イベントに含まれる日付のうち最も遅いもの（会計日・発生日・期限など。日時は含めない）。
latestDay :: DomainEvent -> Maybe Day
latestDay = go
    where
        go :: Data d => d -> Maybe Day
        go x
            | Just day <- cast x = Just day
            | typeOf x == typeRep (Proxy :: Proxy Text) = Nothing
            | typeOf x == typeRep (Proxy :: Proxy UTCTime) = Nothing
            | otherwise = maximum (Nothing : gmapQ go x)


{- | イベントが言及する記録の識別子（統合の競合 MG1 の判定。設計書 9.11.7）。

変更した記録だけでなく、参照した記録も含める（保守的な規則：同じ事実への判断・同じ資源の償却などの二重処理も競合とする）。
勘定科目は除く。科目の変更は帳簿全体に効く記録（'isBookWide'）として扱い、科目の使用は競合にしない。
-}
touchedRecords :: DomainEvent -> Set UUID
touchedRecords = Map.keysSet . touchedRecordKinds


-- | 'touchedRecords' と、それぞれの識別子の型（@Id 'KJournal@ など。表示の接頭辞は 'Domain.Shared.Id.idPrefixes' で引く）。
touchedRecordKinds :: DomainEvent -> Map UUID TypeRep
touchedRecordKinds = go
    where
        go :: Data d => d -> Map UUID TypeRep
        go x
            | t == typeRep (Proxy :: Proxy (Id 'KAccount)) = Map.empty
            | typeRepTyCon t == idCon = Map.fromList [(u, t) | Just u <- gmapQ cast x]
            -- 文字列は識別子を含まない（'Data' では 1 文字ずつの列として辿られるので、中に入らない）
            | t == typeRep (Proxy :: Proxy Text) = Map.empty
            | otherwise = Map.unions (gmapQ go x)
            where
                t = typeOf x
        idCon = typeRepTyCon (typeRep (Proxy :: Proxy (Id 'KFact)))


-- | 帳簿全体に効く記録（勘定科目・会計年度・方針・法令の規則の組・納税者の属性・帳簿の設定・締め）。統合の競合 MG2 の判定に使う。
isBookWide :: DomainEvent -> Bool
isBookWide = \case
    AccountEvent _ -> True
    PeriodEvent _ -> True
    PolicyEvent _ -> True
    LegalRuleEvent _ -> True
    TaxpayerEvent _ -> True
    BookEvent _ -> True
    ClosingEvent _ -> True
    MembershipEvent _ -> True
    -- 利用者の構成・方針・招待は帳簿全体に効く。サインイン・サインアウトは
    -- 会計上の記録に触れないので統合の競合にしない（6.25.3）。
    ActorEvent (ActorSignedIn _) -> False
    ActorEvent (ActorSignedOut _) -> False
    ActorEvent _ -> True
    _ -> False


-- | 本文に書いてある主体（判断した人・確かめた人・取得した人など）を、欄によらずすべて。
actorsIn :: DomainEvent -> [Actor]
actorsIn = \case
    EvidenceEvent (Evidence.EvidenceAcquired e) ->
        [Evidence.acquiredBy (Evidence.artifactAcquisition (Evidence.originalArtifact e))]
    AssessmentEvent (Assessment.AssessmentProposed a) -> [Assessment.assessmentActor a]
    DecisionEvent (Decision.DecisionProposed d) -> [Decision.inputActor (Decision.decisionInput d)]
    IngestionEvent (Ingestion.ObservationIdentified _ _ actor _) -> [actor]
    IngestionEvent (Ingestion.StatementImported _ observations) ->
        [ actor
        | observation <- observations
        , Ingestion.Identified _ actor _ <- [Ingestion.observationResolution observation]
        ]
    ReconciliationEvent (Reconciliation.ReconciliationConfirmed _ actor _) -> [actor]
    ReconciliationEvent (Reconciliation.ReconciliationStarted r) -> case Reconciliation.reconciliationStatus r of
        Reconciliation.ReconciliationConfirmedStatus actor _ -> [actor]
        Reconciliation.ReconciliationSupersededStatus _ actor _ -> [actor]
        _ -> []
    PreservationEvent (Preservation.PreservationRecorded r) -> [Preservation.recordPerformedBy r]
    StorageEvent (Storage.EvidenceVerified v) -> [Storage.verifiedBy v]
    -- 主体に到達する全経路は AttributionSpec で型から列挙して照合する。
    _ -> []
