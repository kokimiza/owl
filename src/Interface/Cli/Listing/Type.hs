-- | 記録を読むコマンドの種類と、その条件（設計書 11.2）。
module Interface.Cli.Listing.Type
    ( ScheduleDetail (..)
    , ForecastDetail (..)
    , Listing (..)
    , RecordQuery (..)
    , MasterTable (..)
    , TotalsQuery (..)
    , DepartmentBreakdown (..)
    , SubaccountScope (..)
    , ItemQuery (..)
    , StatementKind (..)
    , StatementQuery (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Input (AxisRequest)
import Domain.Book.Account (AccountType (..))
import Query.ManagementView (ForecastSetting)
import Query.ScheduleView (PaymentChoice)
import Query.Traceability (NodeKind (..))


{- | 記録を読む操作。識別子はまだ解決していない文字列。
| 一つの契約の予定の見せ方。
-}
data ScheduleDetail
    = -- | 答えと、近い回
      ComingPayments
    | -- | 条件と、全部の回
      WholeSchedule
    | -- | 相手方の予定表と計算の違い
      ComparedSchedule
    | -- | 一つの回の理由
      OnePayment PaymentChoice
    | -- | 全部の回を CSV に書く
      ScheduleFile FilePath
    deriving stock (Eq, Show)


-- | 資金繰り予測の見せ方。
data ForecastDetail
    = -- | 週ごとの残高と、加えた予定
      ForecastBalances
    | -- | モデルと、過去の時点での検証
      ForecastValidity
    | -- | 取引先ごとの回収の傾向
      ForecastSettlement
    deriving stock (Eq, Show)


data Listing
    = -- | 条件に合う記録の一覧
      Records RecordQuery
    | -- | 記録の詳細。受け付ける種類（ほかの種類の識別子は拒む）
      OneRecord [NodeKind] Text
    | MasterRows MasterTable
    | -- | 勘定科目の一覧（会計要素で絞る）
      AccountRows (Maybe AccountType)
    | -- | 科目・時点・内訳
      AccountBalance Text (Maybe Day) SubaccountScope
    | -- | ある科目の補助科目
      Subaccounts Text
    | -- | ある日に知っていたと申告された事実（設計書 6.14.3）
      KnownFacts Day
    | FiscalPeriods
    | -- | 締めの検証の結果（帳簿を変えない）。会計期間・会計年度のどちらか
      ClosingCheck (Either Text Text)
    | -- | 税務判定の一覧
      TaxAssessments
    | -- | 申告の記録の一覧
      TaxReturns
    | -- | 一つの税務判定と根拠
      TaxAssessmentOf Text
    | TaxpayerNow
    | -- | 課税期間ごとの属性と計算方式の、訂正を含む履歴
      TaxpayerHistory
    | OpenItems ItemQuery
    | -- | 契約ごとの次の返済。基準の日・取引先
      LoanSchedules (Maybe Day) (Maybe Text)
    | -- | 一つの契約の全回と根拠。契約（ID・題名・取引先の名前）・基準の日・見せ方
      LoanSchedule Text (Maybe Day) ScheduleDetail
    | -- | 前払・前受の期間配分の一覧（時点・相手方）
      Apportionments (Maybe Day) (Maybe Text)
    | -- | 一つの契約の期間配分（契約・番号・時点・書き出すファイル）
      ApportionmentOf Text (Maybe Int) (Maybe Day) (Maybe FilePath)
    | -- | 分析軸とその値・科目ごとの軸の要否
      DimensionList
    | -- | ある科目の、軸ごとの金額
      DimensionTotals AxisRequest TotalsQuery
    | -- | ある日の部門と階層
      DepartmentTree (Maybe Day)
    | -- | ある科目の、部門ごとの金額（部門ごと・拠点と部門の組ごと）
      DepartmentTotals DepartmentBreakdown TotalsQuery
    | -- | 定期取引の一覧と、処理していない回。基準の日
      RecurringList (Maybe Day)
    | -- | 一つの定期取引の条件と回ごとの仕訳
      RecurringOf Text (Maybe Day)
    | -- | 期首の取崩しの予定。基準の日
      ReversalList (Maybe Day)
    | -- | 資金繰り予測。基準の日・計算の条件・見せ方
      CashForecast (Maybe Day) ForecastSetting ForecastDetail
    | UnresolvedObservations
    | -- | 観測の照合候補
      MatchesFor Text
    | ReviewList
    | DepreciationSchedule Text
    | Statements StatementQuery
    | -- | 報告版の系譜（FR-RPT-026）
      LineageOf Text
    | -- | 報告版の決算日の後の事実（FR-RPT-027）
      SubsequentTo Text
    | -- | 証憑・会計期間（省略時はすべての電子取引データ）
      PreservationStatus (Maybe Text) (Maybe Text)
    | RetentionList (Maybe Text)
    | LegalRules (Maybe Text)
    | EvidenceLocations Text
    | StorageDetail Text
    deriving stock (Eq, Show)


-- | 軸ごとの集計の条件：科目・期間・記録軸の時点（Tx かラベル）。
data TotalsQuery = TotalsQuery {
    totalsAccount :: Text
    , totalsFrom :: Maybe Day
    , totalsTo :: Maybe Day
    , totalsAt :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | 部門の集計の仕方。上の部門へ寄せる階層は、明細の会計日のものか、ある日のものに組み替える。
data DepartmentBreakdown = ByHierarchy (Maybe Day) | ByOfficeAndDepartment
    deriving stock (Eq, Show)


-- | 検索の条件。識別子はまだ解決していない。
data RecordQuery = RecordQuery {
    queryKinds :: [NodeKind]
    , queryFrom :: Maybe Day
    , queryTo :: Maybe Day
    , queryAmount :: Maybe Integer
    , queryAccount :: Maybe Text
    , queryCounterparty :: Maybe Text
    , queryText :: Maybe Text
    }
    deriving stock (Eq, Show)


data MasterTable = OfficeTable | CounterpartyTable | TemplateTable
    deriving stock (Eq, Show)


data SubaccountScope = WholeAccount | EachSubaccount | OneSubaccount Text
    deriving stock (Eq, Show)


data ItemQuery = ItemQuery {
    itemsAccount :: Maybe Text
    , itemsCounterparty :: Maybe Text
    , itemsOverdue :: Bool
    , itemsAsOf :: Maybe Day
    , itemsAt :: Maybe Text
    , itemsAll :: Bool
    -- ^ 決済済みの明細も示す
    }
    deriving stock (Eq, Show)


data StatementKind
    = TrialBalanceTable
    | BalanceSheetTable
    | IncomeStatementTable
    | JournalTable
    | LedgerTable
    deriving stock (Eq, Show)


data StatementQuery = StatementQuery {
    statementKind :: StatementKind
    , statementPeriod :: Maybe Text
    , statementFrom :: Maybe Day
    , statementTo :: Maybe Day
    , statementAt :: Maybe Text
    , statementDrafts :: Bool
    , statementAccount :: Maybe Text
    }
    deriving stock (Eq, Show)
