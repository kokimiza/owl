{- | 記録を読むコマンドの構文（設計書 11.2）：一覧・検索・未確定の確認・残高・報告・法定保存・保存先。

引数を値に分けるだけで、識別子の解決と照会は 'Interface.Controller.Book.Listing' が行う。
構文に合わなければ 'Nothing'（呼び出し側が使い方を示す）。どのコマンドも帳簿を変えない。
-}
module Interface.Cli.Listing
    ( Listing (..)
    , ScheduleDetail (..)
    , ForecastDetail (..)
    , RecordQuery (..)
    , MasterTable (..)
    , TotalsQuery (..)
    , DepartmentBreakdown (..)
    , SubaccountScope (..)
    , ItemQuery (..)
    , StatementKind (..)
    , StatementQuery (..)
    , listing
    )
where

import Text.Read (readMaybe)

import Interface.Cli.Listing.Classification
import Interface.Cli.Listing.Planned
import Interface.Cli.Listing.Preservation
import Interface.Cli.Listing.Record
import Interface.Cli.Listing.Report
import Interface.Cli.Listing.Syntax
import Interface.Cli.Listing.Type
import Query.Traceability (NodeKind (..))


{- | 記録を読むコマンド。帳簿のフォルダと操作を返す。ほかのコマンド（記録する操作など）なら外側が 'Nothing'、
読むコマンドだが構文に合わなければ内側が 'Nothing'。
-}
listing :: [String] -> Maybe (Maybe (FilePath, Listing))
listing = \case
    "find" : rest -> Just (find rest)
    "review" : rest -> Just (bare ReviewList rest)
    "items" : rest -> Just (items rest)
    "forecast" : rest -> Just (forecast rest)
    "dim" : rest -> dimensions rest
    "dept" : rest -> departments rest
    args@("recurring" : _) -> planned args
    args@("reversal" : _) -> planned args
    args@("schedule" : _) -> planned args
    "account" : rest -> accounts rest
    "master" : "list" : rest -> Just (masters rest)
    "master" : "office" : rest -> master OfficeTable OfficeNode rest
    "master" : "counterparty" : rest -> master CounterpartyTable CounterpartyNode rest
    "master" : "template" : rest -> master TemplateTable TemplateNode rest
    "period" : "list" : rest -> Just (bare FiscalPeriods rest)
    "tax" : "list" : rest -> Just (bare TaxAssessments rest)
    "tax" : "returns" : rest -> Just (bare TaxReturns rest)
    "tax" : "show" : rest -> Just (single TaxAssessmentOf rest)
    "taxpayer" : "show" : rest -> Just (bare TaxpayerNow rest)
    "taxpayer" : "history" : rest -> Just (bare TaxpayerHistory rest)
    "policy" : rest -> records PolicyNode rest
    "evidence" : rest -> records EvidenceNode rest
    "import" : rest -> records ImportNode rest
    "event" : "list" : "--known-at" : date : rest -> Just do
        known <- readMaybe date
        bare (KnownFacts known) rest
    "event" : rest -> records FactNode rest
    "close" : rest | "--dry-run" `elem` rest -> Just (closingCheck rest)
    "journal" : rest -> records JournalNode rest
    "reconcile" : rest -> records ReconciliationNode rest
    "asset" : "schedule" : rest -> Just (single DepreciationSchedule rest)
    "asset" : rest -> records ResourceNode rest
    "match" : rest -> matches rest
    "report" : "lineage" : rest -> Just (single LineageOf rest)
    "report" : "subsequent" : rest -> Just (single SubsequentTo rest)
    "report" : rest@(kind : options)
        | Just wanted <- lookup kind statementKinds -> Just (statements wanted options)
        | otherwise -> records ReportNode rest
    "compliance" : "status" : rest -> Just (preservation rest)
    "compliance" : "retention" : rest -> Just (optional RetentionList rest)
    "compliance" : "rules" : rest -> Just (rules rest)
    "storage" : "locate" : rest -> Just (single EvidenceLocations rest)
    "storage" : "show" : rest -> Just (single StorageDetail rest)
    _ -> Nothing
    where
        records kind = \case
            "list" : rest -> Just (recordList kind rest)
            "show" : rest -> Just (single (OneRecord [kind]) rest)
            _ -> Nothing
        master table kind = \case
            "list" : rest -> Just (bare (MasterRows table) rest)
            "show" : rest -> Just (single (OneRecord [kind]) rest)
            _ -> Nothing
