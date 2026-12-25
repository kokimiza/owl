-- | 報告書の種類・状態を表す語（設計書 10.4）。
module Query.Export.Report.Word
    ( reportKindCode
    , reportKindLabel
    , reportStatusLabel
    , reportStatusCode
    )
where

import Data.Text (Text)

import Domain.Reporting (ReportKind (..), ReportStatus (..))


reportKindCode :: ReportKind -> Text
reportKindCode = \case
    TrialBalance -> "trial-balance"
    BalanceSheet -> "balance-sheet"
    IncomeStatement -> "income-statement"


reportKindLabel :: ReportKind -> Text
reportKindLabel = \case
    TrialBalance -> "試算表"
    BalanceSheet -> "貸借対照表"
    IncomeStatement -> "損益計算書"


reportStatusLabel :: ReportStatus -> Text
reportStatusLabel = \case
    Final -> "確定"
    Provisional -> "暫定"
    IncludesDrafts -> "下書き含む"


reportStatusCode :: ReportStatus -> Text
reportStatusCode = \case
    Final -> "final"
    Provisional -> "provisional"
    IncludesDrafts -> "includes-drafts"
