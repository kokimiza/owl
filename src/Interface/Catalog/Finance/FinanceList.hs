{-# LANGUAGE TemplateHaskell #-}

{- | 文言：財務画面（月次ダッシュボードから監査表示まで）。
文言の正本は @messages/finance/finance-list/@ の JSON 定義。
-}
module Interface.Catalog.Finance.FinanceList
    ( FinanceText (..)
    , financeText
    , financeTabTitle
    , financeTabName
    , financeColumns
    )
where

import Data.Text (Text)
import Haraglide.TH (defaultSettings, haraglideDispatcher, settingsBaseLocale, settingsDirectory)

import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Evidence (EvidenceStatus (..))
import Interface.Catalog.Language (Language, localeOf)
import Interface.Controller.Finance.FinanceList (FinanceTab (..))
import Query.FinancialView (AuditKind (..), PendingKind (..))


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "messages/finance/finance-list"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )


data FinanceText
    = Summary Int
    | TrialSummary Int Text Text
    | -- | 集計した日
      AsOfText Text
    | -- | 集計した日と、それより後の転記済みの仕訳の数
      AsOfExcluding Text Int
    | -- | 集計を始めた日
      SinceText Text
    | EmptyText
    | NoFiscalYearText
    | DetailTitle
    | NoValue
    | JoinedSeparator
    | SideName Side
    | ElementName AccountType
    | DashboardItem Int
    | PendingKindName PendingKind
    | AuditKindName AuditKind
    | NeedsReviewMark Bool
    | ConfirmedMark Bool
    | EvidenceStatusName EvidenceStatus
    | TechnicalDetail Text
    | IdDetail Text
    | EvidenceDetail Int
    | OverdueMark
    | Unassigned
    | FilterLabel Text
    deriving stock (Eq, Show)


financeText :: Language -> FinanceText -> Text
financeText lang = \case
    Summary n -> summary locale n
    TrialSummary n d c -> trialSummary locale n d c
    AsOfText day -> asOf locale day
    AsOfExcluding day n -> asOfExcluding locale n day
    SinceText day -> since locale day
    EmptyText -> empty locale
    NoFiscalYearText -> noFiscalYear locale
    DetailTitle -> detailTitle locale
    NoValue -> noValue locale
    JoinedSeparator -> joinedSeparator locale
    SideName Debit -> sideDebit locale
    SideName Credit -> sideCredit locale
    ElementName Asset -> elementAsset locale
    ElementName Liability -> elementLiability locale
    ElementName Equity -> elementEquity locale
    ElementName Income -> elementIncome locale
    ElementName Expense -> elementExpense locale
    DashboardItem 0 -> dashboardItemSales locale
    DashboardItem 1 -> dashboardItemExpenses locale
    DashboardItem 2 -> dashboardItemProfit locale
    DashboardItem 3 -> dashboardItemCash locale
    DashboardItem 4 -> dashboardItemReceivables locale
    DashboardItem 5 -> dashboardItemPayables locale
    DashboardItem 6 -> dashboardItemDrafts locale
    DashboardItem 7 -> dashboardItemPending locale
    DashboardItem _ -> dashboardItemPosted locale
    PendingKindName PendingDraft -> pendingKindDraft locale
    PendingKindName PendingEvidence -> pendingKindEvidence locale
    PendingKindName PendingOverdue -> pendingKindOverdue locale
    PendingKindName PendingUnconfirmedEvidence -> pendingKindUnconfirmed locale
    PendingKindName PendingApproval -> pendingKindApproval locale
    AuditKindName AuditDraft -> auditKindDraft locale
    AuditKindName AuditPosted -> auditKindPosted locale
    AuditKindName AuditReversed -> auditKindReversed locale
    AuditKindName AuditReversal -> auditKindReversal locale
    AuditKindName AuditCorrection -> auditKindCorrection locale
    AuditKindName AuditManual -> auditKindManual locale
    AuditKindName AuditNeedsReview -> auditKindNeedsReview locale
    NeedsReviewMark True -> yes locale
    NeedsReviewMark False -> no locale
    ConfirmedMark True -> confirmedYes locale
    ConfirmedMark False -> confirmedNo locale
    EvidenceStatusName Current -> evidenceStatusCurrent locale
    EvidenceStatusName (Superseded _ _) -> evidenceStatusSuperseded locale
    EvidenceStatusName (Withdrawn _) -> evidenceStatusWithdrawn locale
    TechnicalDetail d -> technicalDetail locale d
    IdDetail e -> idDetail locale e
    EvidenceDetail n -> evidenceDetail locale n
    OverdueMark -> overdueMark locale
    Unassigned -> unassigned locale
    FilterLabel q -> filterLabel locale q
    where
        locale = localeOf lang


financeTabTitle :: Language -> FinanceTab -> Text
financeTabTitle lang = \case
    DashboardTab -> titleDashboard locale
    TrialBalanceTab -> titleTrial locale
    GeneralLedgerTab -> titleGeneral locale
    SubledgerTab -> titleSub locale
    BalanceSheetTab -> titleBalance locale
    ProfitLossTab -> titleProfit locale
    PendingTab -> titlePending locale
    EvidenceCheckTab -> titleEvidence locale
    ClearingTab -> titleClearing locale
    ManagementTab -> titleManagement locale
    AuditTab -> titleAudit locale
    where
        locale = localeOf lang


financeTabName :: Language -> FinanceTab -> Text
financeTabName lang = \case
    DashboardTab -> tabDashboard locale
    TrialBalanceTab -> tabTrial locale
    GeneralLedgerTab -> tabGeneral locale
    SubledgerTab -> tabSub locale
    BalanceSheetTab -> tabBalance locale
    ProfitLossTab -> tabProfit locale
    PendingTab -> tabPending locale
    EvidenceCheckTab -> tabEvidence locale
    ClearingTab -> tabClearing locale
    ManagementTab -> tabManagement locale
    AuditTab -> tabAudit locale
    where
        locale = localeOf lang


-- | タブごとの列の見出し。
financeColumns :: Language -> FinanceTab -> [Text]
financeColumns lang = \case
    DashboardTab -> [columnItem locale, columnAmount locale]
    TrialBalanceTab ->
        [ columnCode locale
        , columnAccount locale
        , columnPresentation locale
        , columnNormalSide locale
        , columnDebit locale
        , columnCredit locale
        , columnBalance locale
        ]
    GeneralLedgerTab ->
        [ columnDate locale
        , columnAccount locale
        , columnCounterAccount locale
        , columnDescription locale
        , columnCounterparty locale
        , columnDebit locale
        , columnCredit locale
        , columnBalance locale
        ]
    SubledgerTab ->
        [ columnAccount locale
        , columnLabel locale
        , columnDebit locale
        , columnCredit locale
        , columnBalance locale
        , columnCount locale
        , columnLastDate locale
        ]
    BalanceSheetTab -> statementHeader
    ProfitLossTab -> statementHeader
    PendingTab ->
        [columnKind locale, columnDate locale, columnTitle locale, columnDetail locale, columnAmount locale]
    EvidenceCheckTab ->
        [ columnEvidenceKind locale
        , columnStatus locale
        , columnCounterparty locale
        , columnDate locale
        , columnAmount locale
        , columnConfirmed locale
        , columnLinked locale
        ]
    ClearingTab ->
        [ columnDate locale
        , columnAccount locale
        , columnCounterparty locale
        , columnOriginal locale
        , columnRemaining locale
        , columnDue locale
        , columnNeedsReview locale
        ]
    ManagementTab ->
        [ columnDepartment locale
        , columnSales locale
        , columnExpenses locale
        , columnProfit locale
        , columnCount locale
        ]
    AuditTab ->
        [ columnKind locale
        , columnDate locale
        , columnDescription locale
        , columnAmount locale
        , columnReason locale
        , columnNeedsReview locale
        ]
    where
        locale = localeOf lang
        statementHeader =
            [ columnCode locale
            , columnAccount locale
            , columnDebit locale
            , columnCredit locale
            , columnBalance locale
            ]
