-- | コントローラー：財務画面のタブと操作（月次から監査まで）。
module Interface.Controller.Finance.FinanceList
    ( FinanceTab (..)
    , FinanceKey (..)
    , nextFinanceTab
    , previousFinanceTab
    )
where


data FinanceTab
    = DashboardTab
    | TrialBalanceTab
    | GeneralLedgerTab
    | SubledgerTab
    | BalanceSheetTab
    | ProfitLossTab
    | PendingTab
    | EvidenceCheckTab
    | ClearingTab
    | ManagementTab
    | AuditTab
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data FinanceKey
    = FinanceNextTab
    | FinancePreviousTab
    | FinancePrevious
    | FinanceNext
    | FinancePagePrevious
    | FinancePageNext
    | FinanceFilter
    | FinanceApprove
    | FinanceExplain
    | FinanceOpenMaster
    | FinanceOpenManagement
    | FinanceOpenExport
    | FinanceHelp
    | FinanceClose
    | FinanceQuit
    deriving stock (Bounded, Enum, Eq, Ord, Show)


nextFinanceTab :: FinanceTab -> FinanceTab
nextFinanceTab tab = if tab == maxBound then minBound else succ tab


previousFinanceTab :: FinanceTab -> FinanceTab
previousFinanceTab tab = if tab == minBound then maxBound else pred tab
