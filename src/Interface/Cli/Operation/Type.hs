-- | 記録の操作の種類と、その入力。
module Interface.Cli.Operation.Type
    ( Operation (..)
    , module Interface.Cli.Operation.Type.Period
    , module Interface.Cli.Operation.Type.Asset
    , module Interface.Cli.Operation.Type.Report
    , module Interface.Cli.Operation.Type.Settlement
    , module Interface.Cli.Operation.Type.Tax
    , module Interface.Cli.Operation.Type.Fact
    , module Interface.Cli.Operation.Type.Ingestion
    , module Interface.Cli.Operation.Type.Evidence
    , module Interface.Cli.Operation.Type.Journal
    , module Interface.Cli.Operation.Type.Decision
    , module Interface.Cli.Operation.Type.Chart
    , module Interface.Cli.Operation.Type.Master
    , module Interface.Cli.Operation.Type.Recurring
    , module Interface.Cli.Operation.Type.Classification
    , module Interface.Cli.Operation.Type.Compliance
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Interface.Cli.Operation.Type.Asset
import Interface.Cli.Operation.Type.Chart
import Interface.Cli.Operation.Type.Classification
import Interface.Cli.Operation.Type.Compliance
import Interface.Cli.Operation.Type.Decision
import Interface.Cli.Operation.Type.Evidence
import Interface.Cli.Operation.Type.Fact
import Interface.Cli.Operation.Type.Ingestion
import Interface.Cli.Operation.Type.Journal
import Interface.Cli.Operation.Type.Master
import Interface.Cli.Operation.Type.Period
import Interface.Cli.Operation.Type.Recurring
import Interface.Cli.Operation.Type.Report
import Interface.Cli.Operation.Type.Settlement
import Interface.Cli.Operation.Type.Tax
import Interface.Controller.Transaction.RecordTransaction (TransactionField (..))


-- | 記録の操作。識別子はまだ解決していない文字列。
data Operation
    = OnPeriod PeriodOperation
    | OnAsset AssetOperation
    | OnReport ReportOperation
    | OnSettlement SettlementOperation
    | OnTax TaxOperation
    | OnFact FactOperation
    | OnIngestion IngestionOperation
    | OnEvidence EvidenceOperation
    | OnJournal JournalOperation
    | OnDecision DecisionOperation
    | OnChart ChartOperation
    | OnMaster MasterOperation
    | OnRecurring RecurringOperation
    | OnClassification ClassificationOperation
    | OnCompliance ComplianceOperation
    | -- | 明細のファイルの取込（ファイル・取込プロファイル・口座の科目コード・網羅する期間）
      ImportStatementOp FilePath Text Text (Maybe (Day, Day))
    | -- | 取引の記録（画面の取引の入力欄と同じ値。欄の読み方と検証は画面と共有する）
      RecordTransactionOp [(TransactionField, Text)]
    deriving stock (Eq, Show)
