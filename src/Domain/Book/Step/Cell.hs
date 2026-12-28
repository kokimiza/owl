-- | 並行して書き換えられない範囲（eyrie の設計書 3.7・8.4）。
module Domain.Book.Step.Cell
    ( Cell (..)
    , SettingKind (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.AgentActor (AgentDraftId)
import Domain.Assessment (AssessmentId)
import Domain.Asset (ResourceId)
import Domain.Book.Account (AccountId, SubaccountId)
import Domain.Clearing (ClearingId)
import Domain.Closing (CloseId)
import Domain.Contract (ContractId)
import Domain.Contract.Schedule (LineKey)
import Domain.Deadline (DeadlineKey)
import Domain.Decision (DecisionId)
import Domain.EntityLifecycle (ClosureKind)
import Domain.Evidence (EvidenceId, LinkId)
import Domain.Fact (FactId)
import Domain.Ingestion (ImportId, ObservationId, ProfileRef)
import Domain.Ledger.Journal (EntryId)
import Domain.Management.Tags
    ( AllocationId
    , BudgetId
    , DepartmentId
    , DimensionId
    , DimensionValueId
    , RecurringId
    )
import Domain.Master.Counterparty (CounterpartyId)
import Domain.Master.JournalTemplate (JournalTemplateId)
import Domain.Master.Office (OfficeId)
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Preservation (ObligationId)
import Domain.ProductionProject (ProductionProjectId)
import Domain.Reconciliation (ReconciliationId)
import Domain.Reporting (ReportId)
import Domain.Royalty (RoyaltyPeriod)
import Domain.Shared.Id (Id, Kind (..), LineId (..))
import Domain.Tax (TaxAssessmentId)
import Domain.TaxReturn (FiledTax, TaxReturnId)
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
    | -- | 契約の内容
      ContractCell ContractId
    | -- | 契約の解約
      ContractEndCell ContractId
    | -- | 契約と証憑の紐付けと、その解除
      ContractEvidenceCell ContractId EvidenceId
    | {- | 返済の条件・その変更・相手方の予定表。変更は記録した順の番号で指され、予定表は前後の変更で効き方が変わるので、
      まとめて一つの範囲にする
      -}
      ContractTermsCell ContractId
    | -- | 予定の回と仕訳の対応付けと、その解除
      SettlementCell ContractId LineKey EntryId
    | -- | 期間配分。番号ごとの内容・途中終了・取消
      ApportionmentCell ContractId Int
    | -- | 期限の完了と、完了の取消
      DeadlineCell DeadlineKey
    | -- | 課税期間の属性
      TaxProfileCell TaxPeriodId
    | -- | 課税期間の消費税の計算方式
      TaxMethodCell TaxPeriodId
    | -- | 税務の判定の置き換え
      TaxAssessmentCell TaxAssessmentId
    | -- | 税目と課税期間ごとの、最初の申告
      InitialReturnCell FiledTax TaxPeriodId
    | -- | 申告の修正・更正と、取下げ
      ReturnAmendmentCell TaxReturnId
    | -- | 報告の承認
      ReportApprovalCell ReportId
    | -- | 制作の完成・公開・中止。制作費は加えるだけで、書き換えない
      ProductionOutcomeCell ProductionProjectId
    | -- | 同じ契約・同じ期間の、最新の見積り
      RoyaltyEstimateCell RoyaltyPeriod
    | -- | 同じ契約・同じ期間の、最新の報告
      RoyaltyReportCell RoyaltyPeriod
    | -- | 会計年度ごとの、決算期の変更
      FiscalYearChangeCell FiscalYearId
    | -- | 種類ごとの、廃業・解散・清算結了
      ClosureCell ClosureKind
    | -- | 対象期間ごとの、継続企業の最新の評価
      GoingConcernCell Text
    | -- | エージェントの下書きの、承認と却下
      AgentDraftCell AgentDraftId
    deriving stock (Data, Eq, Generic, Ord, Show)
