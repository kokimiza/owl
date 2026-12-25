{- | 財務レビュー用の読み取りモデル。

仕訳帳・月次ダッシュボード・試算表・総勘定元帳・補助元帳・貸借対照表／損益計算書・
未処理一覧・証憑確認・消込・管理会計・監査表示を、同じ帳簿状態から純粋に導出する。
金額は最小通貨単位（円）の整数で、確定済み仕訳だけを残高に数える（下書きは未処理に出す）。
-}
module Query.FinancialView
    ( BookLine (..)
    , JournalBookRow (..)
    , journalBook
    , journalBookIn
    , filterJournalBook
    , journalTotals
    , AccountBalanceRow (..)
    , trialBalance
    , allAccountBalances
    , LedgerRow (..)
    , generalLedger
    , accountLedgerIn
    , SubledgerRow (..)
    , subledger
    , DashboardView (..)
    , monthlyDashboard
    , countPostedAfter
    , PendingKind (..)
    , PendingRow (..)
    , pendingItems
    , EvidenceCheckRow (..)
    , evidenceCheckRows
    , ClearingRow (..)
    , clearingEntry
    , clearingLabel
    , clearingRows
    , openItemRows
    , ManagementRow (..)
    , managementRows
    , AuditKind (..)
    , AuditRow (..)
    , auditRows
    , TaxTreatment (..)
    , taxRateOf
    )
where

import Domain.Management.Tags (TaxTreatment (..), taxRateOf)
import Query.FinancialView.AccountBalance
import Query.FinancialView.Audit
import Query.FinancialView.Clearing
import Query.FinancialView.Dashboard
import Query.FinancialView.Department
import Query.FinancialView.EvidenceCheck
import Query.FinancialView.JournalBook
import Query.FinancialView.Ledger
import Query.FinancialView.Pending

