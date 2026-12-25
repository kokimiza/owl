{- | プレゼンター：財務画面（月次・試算表・元帳・BS/PL・未処理・証憑・消込・管理会計・監査）。

中身は 'Query.FinancialView' の純粋な読み取りモデルから作り、ここでは
見出し・要約・行・詳細ペインの文言に詰め替えるだけにする。
-}
module Interface.Presenter.Finance.FinanceList
    ( FinanceRow (..)
    , FinanceScreen (..)
    , presentFinance
    )
where

import Data.Maybe
    ( fromMaybe
    , isJust
    , isNothing
    )
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Text qualified as T

import Application.Port.Resolve.Reference (displayEntryIn, displayEvidenceIn)
import Domain.Book (BookState, bookChart, bookEvidence, bookLedger)
import Domain.Book.Account (accountId, code, findAccount, findAccountByCode)
import Domain.Reporting (ReportKind (..), ReportRange (..))
import Domain.Shared.DateRange (rangeStart)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Shared.Text (isBlank)
import Interface.Catalog.Finance.FinanceList
import Interface.Catalog.Journal.JournalList (groupDigits)
import Interface.Catalog.Keys (financeKeys, hintParts)
import Interface.Catalog.Language (Language)
import Interface.Catalog.Retro (spaceText)
import Interface.Controller.Finance.FinanceList (FinanceTab (..))
import Interface.Controller.Keys (keyHints)
import Interface.Presenter.Reporting.Figure (figureName)
import Interface.Presenter.Traceability.Explain (ExplainSubject (..))
import Query.FinancialView
import Query.StatementTable (StandingStatement (..), StatementRow (..), standingStatement)
import Query.Traceability (NodeRef (EntityNode))


data FinanceRow = FinanceRow {
    financeCells :: [Text]
    , financeDetail :: [Text]
    , financeRef :: Maybe Text
    -- ^ 下書きの確定（承認）対象の短縮 ID。なければ 'Nothing'
    , financeSubject :: Maybe ExplainSubject
    -- ^ 説明の画面で根拠をたどれる対象
    }
    deriving stock (Eq, Show)


data FinanceScreen = FinanceScreen {
    financeTitle :: Text
    , financeTabs :: [(Text, Bool)]
    , financeHeader :: [Text]
    , financeSummary :: Text
    , financeRows :: [FinanceRow]
    , financeEmpty :: Text
    , financeHelp :: [Text]
    , financeDetailTitle :: Text
    }
    deriving stock (Eq, Show)


presentFinance :: Language -> Day -> FinanceTab -> Text -> BookState -> FinanceScreen
presentFinance lang today tab query state =
    FinanceScreen
        (financeTabTitle lang tab)
        [(financeTabName lang t, t == tab) | t <- [minBound .. maxBound]]
        (financeColumns lang tab)
        summary
        rows
        (say (if isJust kind && isNothing statement then NoFiscalYearText else EmptyText))
        (hintParts (keyHints (financeKeys lang)))
        (say DetailTitle)
    where
        say = financeText lang
        kind = statementKindOf tab
        statement = kind >>= \k -> standingStatement k today state
        since =
            [ say (SinceText (T.show (rangeStart range)))
            | Just (StandingStatement (During range) _) <- [statement]
            ]
        allRows = maybe (rowsFor lang today tab state) (const (foldMap (statementRows lang state) statement)) kind
        rows = filter (matches query) allRows
        summary = T.intercalate (say JoinedSeparator) (counts : since <> [asOf | isAsOfTab tab])
        -- 先の日付の記録は集計に入らないので、時点と、入っていない仕訳の数を示す
        asOf = say case countPostedAfter today state of
            0 -> AsOfText (T.show today)
            later -> AsOfExcluding (T.show today) later
        counts = case tab of
            TrialBalanceTab ->
                say
                    ( TrialSummary
                        (length rows)
                        (groupDigits (sum [balanceDebit r | r <- trialBalance today state]))
                        (groupDigits (sum [balanceCredit r | r <- trialBalance today state]))
                    )
            _ -> say (Summary (length rows))
        matches q row
            | isBlank q = True
            | otherwise =
                T.toCaseFold (T.strip q)
                    `T.isInfixOf` T.toCaseFold (T.unwords (financeCells row <> financeDetail row))


-- | 財務諸表のタブが示す報告。
statementKindOf :: FinanceTab -> Maybe ReportKind
statementKindOf = \case
    BalanceSheetTab -> Just BalanceSheet
    ProfitLossTab -> Just IncomeStatement
    _ -> Nothing


-- | 財務諸表の行。科目の行は、同じ範囲の構成要素をたどる。導出した行（繰越利益など）には、たどる先がない。
statementRows :: Language -> BookState -> StandingStatement -> [FinanceRow]
statementRows lang state statement = map rowOf (standingStatementRows statement)
    where
        rowOf row =
            FinanceRow
                cells
                cells
                Nothing
                (flip BalanceSubject (standingStatementRange statement) <$> statementAccount row)
            where
                cells =
                    [ maybe (financeText lang NoValue) code (statementAccount row >>= (`findAccount` bookChart state))
                    , indented (statementDepth row) (figureName lang (statementKey row) (statementLabel row))
                    , groupDigits (statementDebit row)
                    , groupDigits (statementCredit row)
                    , groupDigits (statementAmount row)
                    ]


indented :: Int -> Text -> Text
indented depth value = T.replicate (2 * depth) spaceText <> value


-- | 集計する日までの記録だけを示すタブ（残りはすべての記録を示す）。
isAsOfTab :: FinanceTab -> Bool
isAsOfTab = \case
    DashboardTab -> True
    TrialBalanceTab -> True
    BalanceSheetTab -> True
    ProfitLossTab -> True
    PendingTab -> True
    ClearingTab -> True
    ManagementTab -> True
    GeneralLedgerTab -> False
    SubledgerTab -> False
    EvidenceCheckTab -> False
    AuditTab -> False


rowsFor :: Language -> Day -> FinanceTab -> BookState -> [FinanceRow]
rowsFor lang today tab state = case tab of
    DashboardTab ->
        [ simple [say (DashboardItem i), groupDigits value]
        | (i, value) <-
            zip
                [0 ..]
                [ dashboardSales d
                , dashboardExpenses d
                , dashboardProfit d
                , dashboardCash d
                , dashboardReceivables d
                , dashboardPayables d
                , fromIntegral (dashboardDraftCount d)
                , fromIntegral (dashboardPendingCount d)
                , fromIntegral (dashboardPostedThisMonth d)
                ]
        ]
        where
            d = monthlyDashboard today state
    TrialBalanceTab -> map balanceRow (trialBalance today state)
    GeneralLedgerTab ->
        [ FinanceRow
            [ T.show (ledgerDate r)
            , ledgerAccountCode r <> say JoinedSeparator <> ledgerAccountName r
            , joined (ledgerCounterAccounts r)
            , ledgerDescription r
            , fromMaybe (say NoValue) (ledgerCounterparty r)
            , amount (ledgerDebit r)
            , amount (ledgerCredit r)
            , groupDigits (ledgerRunningBalance r)
            ]
            [say (IdDetail (displayEntryIn (bookLedger state) (ledgerEntry r)))]
            Nothing
            (entry (ledgerEntry r))
        | r <- generalLedger state
        ]
    SubledgerTab ->
        [ simple
            [ subledgerAccountCode r <> say JoinedSeparator <> subledgerAccountName r
            , subledgerLabel r
            , groupDigits (subledgerDebit r)
            , groupDigits (subledgerCredit r)
            , groupDigits (subledgerBalance r)
            , T.show (subledgerCount r)
            , maybe (say NoValue) T.show (subledgerLastDate r)
            ]
        | r <- subledger state
        ]
    BalanceSheetTab -> []
    ProfitLossTab -> []
    PendingTab ->
        [ FinanceRow
            [ say (PendingKindName (pendingKind r))
            , maybe (say NoValue) T.show (pendingDate r)
            , pendingTitle r
            , pendingDetail r
            , groupDigits (pendingAmount r)
            ]
            (maybe [] (\e -> [say (IdDetail (displayEntryIn (bookLedger state) e))]) (pendingEntry r))
            ( case pendingKind r of
                PendingDraft -> displayEntryIn (bookLedger state) <$> pendingEntry r
                _ -> Nothing
            )
            (pendingEntry r >>= entry)
        | r <- pendingItems today state
        ]
    EvidenceCheckTab ->
        [ FinanceRow
            [ evidenceCheckKind r
            , statusText (evidenceCheckStatus r)
            , fromMaybe (say NoValue) (evidenceCheckCounterparty r)
            , maybe (say NoValue) T.show (evidenceCheckDate r)
            , maybe (say NoValue) groupDigits (evidenceCheckAmount r)
            , say (ConfirmedMark (evidenceCheckConfirmed r))
            , T.show (evidenceCheckLinkedCount r)
            ]
            [ say (IdDetail (displayEvidenceIn (bookEvidence state) (evidenceCheckId r)))
            , T.unwords
                [ groupDigits taxable <> say JoinedSeparator <> groupDigits tax
                | (_, taxable, tax) <- evidenceCheckTax r
                ]
            ]
            Nothing
            (Just (RecordSubject (EntityNode (RefEvidence (evidenceCheckId r)))))
        | r <- evidenceCheckRows state
        ]
    ClearingTab ->
        [ FinanceRow
            [ T.show (clearingDate r)
            , clearingAccountCode r <> say JoinedSeparator <> clearingAccountName r
            , clearingLabel r
            , groupDigits (clearingOriginal r)
            , groupDigits (clearingRemaining r)
            , maybe (say NoValue) T.show (clearingDueDate r)
            , if clearingOverdue r then say OverdueMark else say NoValue
            ]
            [say (IdDetail (displayEntryIn (bookLedger state) (clearingEntry r)))]
            Nothing
            (Just (RecordSubject (EntityNode (RefLine (clearingLine r)))))
        | r <- clearingRows today state
        ]
    ManagementTab ->
        [ simple
            [ if T.null (managementLabel r) then say Unassigned else managementLabel r
            , groupDigits (managementSales r)
            , groupDigits (managementExpenses r)
            , groupDigits (managementProfit r)
            , T.show (managementCount r)
            ]
        | r <- managementRows today state
        ]
    AuditTab ->
        [ FinanceRow
            [ say (AuditKindName (auditKind r))
            , T.show (auditDate r)
            , auditDescription r
            , groupDigits (auditAmount r)
            , fromMaybe (say NoValue) (auditReason r)
            , say (NeedsReviewMark (auditNeedsReview r))
            ]
            [ say (EvidenceDetail (auditEvidenceCount r))
            , say (IdDetail (displayEntryIn (bookLedger state) (auditEntry r)))
            , say (TechnicalDetail (auditTechnical r))
            ]
            ( case auditKind r of
                AuditDraft -> Just (displayEntryIn (bookLedger state) (auditEntry r))
                _ -> Nothing
            )
            (entry (auditEntry r))
        | r <- auditRows state
        ]
    where
        say = financeText lang
        simple cells = FinanceRow cells cells Nothing Nothing
        entry = Just . RecordSubject . EntityNode . RefJournal
        -- 残高の行は、その日の残高の構成要素をたどる
        balanceOf r cells =
            (simple cells) {
                financeSubject =
                    (`BalanceSubject` AsOfDay today) . accountId <$> findAccountByCode (balanceCode r) (bookChart state)
                }
        amount n = if n == 0 then say NoValue else groupDigits n
        joined values
            | null values = say NoValue
            | otherwise = T.intercalate (say JoinedSeparator) values
        balanceRow r =
            balanceOf
                r
                [ balanceCode r
                , indented (balanceDepth r) (balanceName r)
                , if T.null (balancePresentation r)
                    then say (ElementName (balanceType r))
                    else balancePresentation r
                , say (SideName (balanceNormalSide r))
                , groupDigits (balanceDebit r)
                , groupDigits (balanceCredit r)
                , groupDigits (balanceAmount r)
                ]
        statusText status = say (EvidenceStatusName status)
