-- | 並行して書き換えられない範囲と、イベントが書き換える範囲（eyrie の設計書 3.7・8.4）。
module Domain.Book.Step.Cell
    ( Cell (..)
    , SettingKind (..)
    , cellOf
    )
where

import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Assessment (AssessmentEvent (..), AssessmentId)
import Domain.Asset (AssetEvent (..), ResourceId)
import Domain.Book.Account (AccountEvent (..), AccountId, SubaccountId)
import Domain.Book.Settings (BookEvent (..), BookSetting (..))
import Domain.Clearing (ClearingId)
import Domain.Closing (CloseId, ClosingEvent (..))
import Domain.Decision (DecisionEvent (..), DecisionId)
import Domain.Event (DomainEvent (..))
import Domain.Evidence (EvidenceEvent (..), EvidenceId, LinkId, evidenceId)
import Domain.Fact (FactEvent (..), FactId)
import Domain.Ingestion (ImportId, IngestionEvent (..), ObservationId, ProfileRef, importId)
import Domain.Ledger.Journal (EntryId, JournalEvent (..), entryId)
import Domain.Management
    ( AllocationVersion (..)
    , DimensionValue (..)
    , ManagementEvent (..)
    , TagReassignment (..)
    )
import Domain.Management.Tags
    ( AllocationId
    , BudgetId
    , DepartmentId
    , DimensionId
    , DimensionValueId
    , RecurringId
    )
import Domain.Master.Counterparty (CounterpartyEvent (..), CounterpartyId)
import Domain.Master.JournalTemplate (JournalTemplateEvent (..), JournalTemplateId)
import Domain.Master.Office (OfficeEvent (..), OfficeId)
import Domain.Policy (PolicyEvent (..))
import Domain.Preservation (ObligationId, PreservationEvent (..))
import Domain.Reconciliation
    ( ReconciliationEvent (..)
    , ReconciliationId
    , justificationTarget
    , pairObservation
    )
import Domain.Shared.Id (Id, Kind (..), LineId (..))
import Domain.Taxpayer (TaxPeriodId)


data SettingKind = NameSetting | EntitySetting | CurrencySetting | TimeZoneSetting
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 並行して書き換えられない範囲。
data Cell
    = SettingCell SettingKind
    | -- | 科目の名称・親・使用の状態・指定の要否。別々の項目でも、同じ科目への二つの変更は人が選ぶ
      AccountCell AccountId
    | SubaccountCell AccountId SubaccountId
    | -- | 仕訳の内容。下書きの作成・編集・破棄
      EntryCell EntryId
    | -- | 仕訳の確定。内容とは分ける。同じ下書きを二台が作った後に、片方だけが確定することがある
      PostingCell EntryId
    | -- | 重なって見える二つの仕訳を、別の取引だと確かめたこと
      DistinctionCell EntryId EntryId
    | -- | 期首の取崩しの予定の取りやめ
      ReversalPlanCell EntryId
    | -- | 消込の取消・訂正
      ClearingCell ClearingId
    | -- | 締めの再開
      CloseCell CloseId
    | -- | 方針の採用。版の番号と適用開始日の順は、方針の全体で決まる
      PolicyCell
    | -- | 判断の確定・取下げ・差し替え
      DecisionCell DecisionId
    | -- | 評価の確定・取下げ・置き換え
      AssessmentCell AssessmentId
    | -- | 事実の内容・確定・取消。下書きの編集・確定・破棄を含む
      FactCell FactId
    | FactLinkCell (Id 'KLink)
    | -- | 証憑の登録。同じ識別子で、違う内容を登録しない
      AcquisitionCell EvidenceId
    | -- | 自動で読み取った記載事項。人が確認した内容とは分ける
      ExtractedFieldsCell EvidenceId
    | ConfirmedFieldsCell EvidenceId
    | EvidenceCounterpartyCell EvidenceId
    | -- | 証憑の取下げ・差し替え
      EvidenceStatusCell EvidenceId
    | -- | 証憑の関連付けの解除、証憑がないことの宣言の撤回
      EvidenceLinkCell LinkId
    | ClassificationCell EvidenceId
    | -- | 保存義務の再計算・解除
      ObligationCell ObligationId
    | PracticeCell TaxPeriodId
    | -- | 取込プロファイルの版。同じ番号で、違う読み方を定めない
      ProfileCell ProfileRef
    | -- | 明細の取込。同じ識別子で、違う内容を取り込まない
      ImportCell ImportId
    | -- | 明細の行の扱い。どの事実か・重複か・対象外か・未処理か
      ObservationCell ObservationId
    | -- | 行の候補ではないとした事実
      RejectionCell ObservationId FactId
    | -- | 照合での、行の対応付けと解除
      PairCell ReconciliationId ObservationId
    | -- | 照合で説明した差異
      JustificationCell ReconciliationId (Either ObservationId LineId)
    | -- | 照合の確定
      ReconciliationCell ReconciliationId
    | -- | 資産を使い始めた日
      AvailabilityCell ResourceId
    | -- | 取引先の内容と使用の状態
      CounterpartyCell CounterpartyId
    | -- | 拠点の内容と閉鎖
      OfficeCell OfficeId
    | -- | どの拠点を主たる拠点とするか
      PrimaryOfficeCell
    | -- | 仕訳辞書の内容と使用の状態
      JournalTemplateCell JournalTemplateId
    | -- | 分析軸の使用の停止
      DimensionCell DimensionId
    | DimensionValueCell DimensionId DimensionValueId
    | -- | 部門の閉鎖
      DepartmentCell DepartmentId
    | -- | 部門の親子関係。一つの版が全部門の親を持つので、適用開始日が違っても、後の版が並行した変更を消す
      HierarchyCell
    | -- | 定期取引の、適用開始日ごとの金額
      RecurringAmountCell RecurringId Day
    | RecurringStopCell RecurringId
    | -- | 明細の、転記後の割当
      LineTagCell LineId
    | -- | 予算の版。後の版が前の版に代わる
      BudgetCell BudgetId
    | -- | 配賦の規則の、適用開始日ごとの版
      AllocationCell AllocationId Day
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 前の値を消す書き換えなら、その範囲。加えるだけの記録にはない。
cellOf :: DomainEvent -> Maybe Cell
cellOf = \case
    BookEvent event -> case event of
        BookCreated _ -> Nothing
        BookSettingChanged _ new _ -> Just (SettingCell (kindOf new))
    AccountEvent event -> case event of
        AccountAdded _ -> Nothing
        SubaccountAdded _ _ -> Nothing
        AccountRenamed i _ _ _ -> Just (AccountCell i)
        AccountMoved i _ _ -> Just (AccountCell i)
        AccountDeactivated i _ -> Just (AccountCell i)
        AccountReactivated i _ -> Just (AccountCell i)
        SubaccountRequirementChanged i _ _ -> Just (AccountCell i)
        AxisRequirementSet i _ _ _ -> Just (AccountCell i)
        SubaccountChanged i s _ _ _ -> Just (SubaccountCell i s)
        SubaccountDeactivated i s _ -> Just (SubaccountCell i s)
        SubaccountReactivated i s _ -> Just (SubaccountCell i s)
    JournalEvent event -> case event of
        JournalDrafted e -> Just (EntryCell (entryId e))
        JournalDraftEdited e -> Just (EntryCell (entryId e))
        JournalDraftDiscarded i -> Just (EntryCell i)
        JournalPosted i _ -> Just (PostingCell i)
        EntriesDistinguished a (b :| []) _ -> Just (DistinctionCell (min a b) (max a b))
        EntriesDistinguished {} -> Nothing
    CounterpartyEvent event -> case event of
        CounterpartyRegistered _ _ -> Nothing
        CounterpartyChanged i _ _ -> Just (CounterpartyCell i)
        CounterpartyDeactivated i _ -> Just (CounterpartyCell i)
        CounterpartyReactivated i _ -> Just (CounterpartyCell i)
    OfficeEvent event -> case event of
        OfficeRegistered {} -> Nothing
        OfficeChanged i _ _ -> Just (OfficeCell i)
        PrimaryOfficeChanged {} -> Just PrimaryOfficeCell
        OfficeClosed i _ _ -> Just (OfficeCell i)
    JournalTemplateEvent event -> case event of
        JournalTemplateRegistered _ _ -> Nothing
        JournalTemplateChanged i _ _ -> Just (JournalTemplateCell i)
        JournalTemplateDeactivated i _ -> Just (JournalTemplateCell i)
        JournalTemplateReactivated i _ -> Just (JournalTemplateCell i)
    ManagementEvent event -> case event of
        DimensionRegistered _ _ -> Nothing
        DimensionValueAdded _ _ -> Nothing
        DimensionValueChanged i value _ -> Just (DimensionValueCell i (valueId value))
        DimensionDeactivated i _ -> Just (DimensionCell i)
        DepartmentRegistered _ _ -> Nothing
        DepartmentClosed i _ _ -> Just (DepartmentCell i)
        HierarchyVersionAdopted _ -> Just HierarchyCell
        RecurringRegistered _ _ -> Nothing
        RecurringAmountChanged i from _ _ -> Just (RecurringAmountCell i from)
        RecurringStopped i _ _ -> Just (RecurringStopCell i)
        LineTagsReassigned change -> Just (LineTagCell (LineId (tagEntry change) (tagLine change)))
        ReversalWithdrawn i _ -> Just (ReversalPlanCell i)
        BudgetEditionRecorded i _ _ -> Just (BudgetCell i)
        AllocationVersionAdopted i version -> Just (AllocationCell i (avEffectiveFrom version))
    ClosingEvent event -> case event of
        PeriodClosed _ -> Nothing
        FiscalYearClosed _ -> Nothing
        PeriodReopened i _ -> Just (CloseCell i)
        FiscalYearReopened i _ -> Just (CloseCell i)
    PolicyEvent (PolicyVersionAdopted _) -> Just PolicyCell
    DecisionEvent event -> case event of
        DecisionProposed _ -> Nothing
        DecisionConfirmed i -> Just (DecisionCell i)
        DecisionProposalWithdrawn i _ -> Just (DecisionCell i)
        DecisionSuperseded i _ _ -> Just (DecisionCell i)
    AssessmentEvent event -> case event of
        AssessmentProposed _ -> Nothing
        AssessmentConfirmed i _ -> Just (AssessmentCell i)
        AssessmentWithdrawn i _ -> Just (AssessmentCell i)
        AssessmentSuperseded i _ _ -> Just (AssessmentCell i)
    FactEvent event -> case event of
        FactRecorded _ -> Nothing
        DraftFactEdited i _ -> Just (FactCell i)
        DraftFactDiscarded i -> Just (FactCell i)
        FactConfirmed i -> Just (FactCell i)
        FactRevised i _ -> Just (FactCell i)
        FactRetracted i _ _ -> Just (FactCell i)
        FactsLinked _ -> Nothing
        FactLinkRevoked i _ -> Just (FactLinkCell i)
    EvidenceEvent event -> case event of
        EvidenceAcquired e -> Just (AcquisitionCell (evidenceId e))
        DocumentFieldsExtracted i _ -> Just (ExtractedFieldsCell i)
        DocumentFieldsConfirmed i _ -> Just (ConfirmedFieldsCell i)
        EvidenceSuperseded i _ _ -> Just (EvidenceStatusCell i)
        EvidenceWithdrawn i _ -> Just (EvidenceStatusCell i)
        EvidenceLinked _ -> Nothing
        EvidenceUnlinked i _ -> Just (EvidenceLinkCell i)
        EvidenceWaived _ -> Nothing
        EvidenceWaiverRevoked i _ -> Just (EvidenceLinkCell i)
        EvidenceCounterpartyChanged i _ _ -> Just (EvidenceCounterpartyCell i)
    PreservationEvent event -> case event of
        EvidenceClassified e _ -> Just (ClassificationCell e)
        ObligationEstablished _ -> Nothing
        RetentionRecalculated i _ -> Just (ObligationCell i)
        ObligationReleased i _ _ _ -> Just (ObligationCell i)
        PracticeDeclared period _ -> Just (PracticeCell period)
        InspectionExported {} -> Nothing
        PreservationRecorded _ -> Nothing
        ComplianceAssessed _ -> Nothing
    IngestionEvent event -> case event of
        ImportProfileDefined ref _ -> Just (ProfileCell ref)
        StatementImported batch _ -> Just (ImportCell (importId batch))
        ObservationIdentified i _ _ _ -> Just (ObservationCell i)
        MatchCandidateRejected i fact _ -> Just (RejectionCell i fact)
        ObservationMarkedDuplicate i _ _ -> Just (ObservationCell i)
        ObservationIgnored i _ -> Just (ObservationCell i)
        ObservationUnresolved i _ -> Just (ObservationCell i)
    ReconciliationEvent event -> case event of
        ReconciliationStarted _ -> Nothing
        ItemsPaired i pair -> Just (PairCell i (pairObservation pair))
        ItemsUnpaired i obs _ -> Just (PairCell i obs)
        DifferenceJustified i difference -> Just (JustificationCell i (justificationTarget difference))
        ReconciliationConfirmed i _ _ -> Just (ReconciliationCell i)
    AssetEvent event -> case event of
        ResourceMadeAvailable i _ _ -> Just (AvailabilityCell i)
        -- 評価・見積り・処分は、一緒に記録する判断の範囲で確かめる
        ResourceRegistered _ -> Nothing
        AssetValuationEstablished _ -> Nothing
        AssetEstimateRevised _ _ -> Nothing
        AssetDisposed _ _ -> Nothing
    _ -> Nothing


kindOf :: BookSetting -> SettingKind
kindOf = \case
    RenameBook _ -> NameSetting
    ChangeEntity _ -> EntitySetting
    ChangeCurrency _ -> CurrencySetting
    ChangeTimeZone _ -> TimeZoneSetting
