{- | 財務レビュー用の読み取りモデル。

仕訳帳・月次ダッシュボード・試算表・総勘定元帳・補助元帳・貸借対照表／損益計算書・
未処理一覧・証憑確認・消込・管理会計・監査表示を、同じ帳簿状態から純粋に導出する。
金額は最小通貨単位（円）の整数で、確定済み仕訳だけを残高に数える（下書きは未処理に出す）。
-}
module Query.FinancialView
    ( BookLine (..)
    , JournalBookRow (..)
    , journalBook
    , filterJournalBook
    , journalTotals
    , AccountBalanceRow (..)
    , trialBalance
    , allAccountBalances
    , financialStatementRows
    , LedgerRow (..)
    , generalLedger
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

import Data.Containers.ListUtils (nubOrd)
import Data.List (groupBy, mapAccumL, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day, toGregorian)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Domain.Book
    ( BookState
    , bookChart
    , bookClearing
    , bookCounterparties
    , bookEvidence
    , bookLedger
    , bookManagement
    , bookOffices
    )
import Domain.Book.Account
    ( Account
    , AccountId
    , AccountStatus (..)
    , AccountType (..)
    , Side (..)
    , accountId
    , accountType
    , code
    , deriveNormalSide
    , findAccount
    , findAllAccounts
    , findSubaccount
    , name
    , openItem
    , parent
    , postable
    , status
    , subaccountName
    )
import Domain.Clearing
    ( allocatedAmount
    , allocationList
    , appliedOn
    , clearingStatus
    , findAllClearings
    , origination
    )
import Domain.Evidence
    ( DocumentFields (..)
    , EvidenceId
    , EvidenceStatus (..)
    , FieldReading (..)
    , LinkStatus (..)
    , TaxRateAmount (..)
    , WaiverStatus (..)
    , documentKindCode
    , evidenceCounterparty
    , evidenceId
    , evidenceKind
    , evidenceStatus
    , findAllEvidence
    , findAllLinks
    , findAllWaivers
    , linkStatus
    , linkSubject
    , linkedEvidence
    , readField
    , waiverStatus
    , waiverSubject
    )
import Domain.Ledger.Journal
    ( EntryId
    , EntryKind (..)
    , EntryStatus (..)
    , JournalEntry
    , JournalLine
    , Origin (..)
    , accountingDate
    , creditTotal
    , debitTotal
    , description
    , entryId
    , entryKind
    , entryStatus
    , findDraftEntries
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineCounterparty
    , lineDueDate
    , lineMemo
    , lineNo
    , lineSide
    , lineSubaccount
    , origin
    , reversedBy
    )
import Domain.Management
    ( departmentContent
    , departmentName
    , effectiveTags
    , findDepartment
    )
import Domain.Management.Tags
    ( LineTax (..)
    , TaxTreatment (..)
    , calculateTaxAmount
    , tagDepartment
    , tagOffice
    , tagTax
    , taxRateOf
    )
import Domain.Master.Counterparty
    ( CounterpartyId
    , counterpartyContent
    , counterpartyName
    , findCounterparty
    )
import Domain.Master.Office (findOffice, officeContent, officeName)
import Domain.Shared.Id (LineId (..))
import Domain.Shared.Money (minor, toMoney)
import Domain.Shared.Reason (reasonToText)
import Domain.Shared.Ref (EntityRef (..))

import Domain.Clearing qualified as Clearing


-- 仕訳帳 ------------------------------------------------------------------

data BookLine = BookLine {
    bookLineNo :: Int
    , bookLineSide :: Side
    , bookLineAccountCode :: Text
    , bookLineAccountName :: Text
    , bookLineSubaccountName :: Maybe Text
    , bookLineAmount :: Integer
    , bookLineCounterparty :: Maybe Text
    , bookLineDepartment :: Maybe Text
    , bookLineOffice :: Maybe Text
    , bookLineTax :: Maybe LineTax
    , bookLineTaxAmount :: Integer
    , bookLineDueDate :: Maybe Day
    , bookLineMemo :: Maybe Text
    }
    deriving stock (Eq, Show)


data JournalBookRow = JournalBookRow {
    bookEntry :: EntryId
    , bookDate :: Day
    , bookDescription :: Text
    , bookStatus :: EntryStatus
    , bookDebitLines :: [BookLine]
    , bookCreditLines :: [BookLine]
    , bookCounterpartyNames :: [Text]
    , bookTaxTreatments :: [TaxTreatment]
    , bookEvidenceCount :: Int
    , bookEvidenceIds :: [EvidenceId]
    , bookWaived :: Bool
    , bookTotal :: Integer
    , bookCreditTotal :: Integer
    , bookOrigin :: Origin
    , bookReversedBy :: Maybe EntryId
    }
    deriving stock (Eq, Show)


allEntries :: BookState -> [JournalEntry]
allEntries state =
    sortOn
        (\e -> (accountingDate e, entryId e))
        (findPostedEntries (bookLedger state) <> findDraftEntries (bookLedger state))


postedEntries :: BookState -> [JournalEntry]
postedEntries state = sortOn (\e -> (accountingDate e, entryId e)) (findPostedEntries (bookLedger state))


-- | @day@ より後の会計日の、転記済みの仕訳の数（@day@ の時点の集計に入らないもの）。
countPostedAfter :: Day -> BookState -> Int
countPostedAfter day state = length [e | e <- findPostedEntries (bookLedger state), accountingDate e > day]


accountOf :: BookState -> JournalLine -> Maybe Account
accountOf state line = findAccount (lineAccount line) (bookChart state)


counterpartyNameOf :: BookState -> JournalLine -> Maybe Text
counterpartyNameOf state line =
    counterpartyName . counterpartyContent
        <$> (lineCounterparty line >>= flip findCounterparty (bookCounterparties state))


bookLineOf :: BookState -> JournalEntry -> JournalLine -> BookLine
bookLineOf state entry line =
    BookLine
        (lineNo line)
        (lineSide line)
        (maybe mempty code account)
        (maybe mempty name account)
        ( subaccountName
            <$> (lineSubaccount line >>= \sub -> findSubaccount (lineAccount line) sub (bookChart state))
        )
        amount
        (counterpartyNameOf state line)
        ( departmentName . departmentContent
            <$> (tagDepartment tags >>= flip findDepartment (bookManagement state))
        )
        (officeName . officeContent <$> (tagOffice tags >>= flip findOffice (bookOffices state)))
        (tagTax tags)
        (maybe 0 (\tax -> fromMaybe (calculateTaxAmount tax amount) (lineTaxAmount tax)) (tagTax tags))
        (lineDueDate line)
        (lineMemo line)
    where
        account = accountOf state line
        amount = minor (toMoney (lineAmount line))
        tags = effectiveTags (bookManagement state) entry line


evidenceOf :: BookState -> EntryId -> [EvidenceId]
evidenceOf state entry =
    [ linkedEvidence link
    | link <- findAllLinks (bookEvidence state)
    , linkSubject link == RefJournal entry
    , linkStatus link == Linked
    ]


waivedOf :: BookState -> EntryId -> Bool
waivedOf state entry =
    any
        (\w -> waiverSubject w == RefJournal entry && waiverStatus w == InEffect)
        (findAllWaivers (bookEvidence state))


journalBook :: BookState -> [JournalBookRow]
journalBook state = map rowOf (allEntries state)
    where
        rowOf entry =
            JournalBookRow
                (entryId entry)
                (accountingDate entry)
                (description entry)
                (entryStatus entry)
                [bookLineOf state entry line | line <- journalLines entry, lineSide line == Debit]
                [bookLineOf state entry line | line <- journalLines entry, lineSide line == Credit]
                (nubOrd (mapMaybe (counterpartyNameOf state) (journalLines entry)))
                ( nubOrd
                    [ lineTaxTreatment tax
                    | line <- journalLines entry
                    , Just tax <- [tagTax (effectiveTags (bookManagement state) entry line)]
                    ]
                )
                (length evidence)
                evidence
                (waivedOf state (entryId entry))
                (debitTotal entry)
                (creditTotal entry)
                (origin entry)
                (reversedBy entry)
            where
                evidence = evidenceOf state (entryId entry)


-- | 摘要・科目・取引先・部門・日付への部分一致（英字の大小は区別しない）。
filterJournalBook :: Text -> [JournalBookRow] -> [JournalBookRow]
filterJournalBook query rows
    | T.null (T.strip query) = rows
    | otherwise = filter matches rows
    where
        needle = T.toCaseFold (T.strip query)
        matches row = needle `T.isInfixOf` T.toCaseFold (searchable row)
        searchable row =
            T.unwords
                ( [T.show (bookDate row), bookDescription row]
                    <> bookCounterpartyNames row
                    <> concatMap lineText (bookDebitLines row <> bookCreditLines row)
                )
        lineText line =
            [ bookLineAccountCode line
            , bookLineAccountName line
            , fromMaybe mempty (bookLineSubaccountName line)
            , fromMaybe mempty (bookLineDepartment line)
            , fromMaybe mempty (bookLineMemo line)
            ]


-- | 件数・借方合計・貸方合計。
journalTotals :: [JournalBookRow] -> (Int, Integer, Integer)
journalTotals rows =
    (length rows, sum (map bookTotal rows), sum (map bookCreditTotal rows))


-- 試算表・財務諸表 ----------------------------------------------------------

data AccountBalanceRow = AccountBalanceRow {
    balanceCode :: Text
    , balanceName :: Text
    , balanceType :: AccountType
    , balanceDepth :: Int
    , balanceNormalSide :: Side
    , balancePresentation :: Text
    -- ^ 表示区分（親の集計科目名。なければ要素名の材料として空）
    , balanceDebit :: Integer
    , balanceCredit :: Integer
    , balanceAmount :: Integer
    -- ^ 通常残高側を正とした残高
    , balanceActive :: Bool
    , balancePostable :: Bool
    }
    deriving stock (Eq, Show)


-- | 科目ごとの借方・貸方合計（確定済み、@asOf@ 以前）。集計科目は子孫を含む。
accountTotals :: Day -> BookState -> Map AccountId (Integer, Integer)
accountTotals asOf state =
    Map.fromListWith
        add
        [ (ancestor, amounts line)
        | entry <- postedEntries state
        , accountingDate entry <= asOf
        , line <- journalLines entry
        , ancestor <- ancestry (lineAccount line)
        ]
    where
        add (d1, c1) (d2, c2) = (d1 + d2, c1 + c2)
        amounts line = case lineSide line of
            Debit -> (minor (toMoney (lineAmount line)), 0)
            Credit -> (0, minor (toMoney (lineAmount line)))
        ancestry accountId' = accountId' : maybe [] ancestry (parent =<< findAccount accountId' (bookChart state))


depthOf :: BookState -> Account -> Int
depthOf state account = maybe 0 (\p -> 1 + maybe 0 (depthOf state) (findAccount p (bookChart state))) (parent account)


balanceRowOf :: BookState -> Map AccountId (Integer, Integer) -> Account -> AccountBalanceRow
balanceRowOf state totals account =
    AccountBalanceRow
        (code account)
        (name account)
        (accountType account)
        (depthOf state account)
        normal
        (maybe mempty name (parent account >>= flip findAccount (bookChart state)))
        debit
        credit
        (case normal of Debit -> debit - credit; Credit -> credit - debit)
        (status account == Active)
        (postable account)
    where
        (debit, credit) = fromMaybe (0, 0) (Map.lookup (accountId account) totals)
        normal = deriveNormalSide account


-- | 試算表：転記科目の行（借方合計＝貸方合計）。残高零の科目も科目マスタとして残す。
trialBalance :: Day -> BookState -> [AccountBalanceRow]
trialBalance asOf state =
    sortOn
        (\r -> (balanceType r, balanceCode r))
        [ balanceRowOf state totals account
        | account <- findAllAccounts (bookChart state)
        , postable account
        ]
    where
        totals = accountTotals asOf state


-- | 全科目の残高（集計科目は子孫を含む）。科目マスタの残高表示に使う。
allAccountBalances :: Day -> BookState -> [AccountBalanceRow]
allAccountBalances asOf state =
    sortOn
        (\r -> (balanceType r, balanceCode r))
        [balanceRowOf state totals account | account <- findAllAccounts (bookChart state)]
    where
        totals = accountTotals asOf state


-- | 貸借対照表・損益計算書の行：指定した要素の科目（集計科目を含む、残高のある行と要素行）。
financialStatementRows :: [AccountType] -> Day -> BookState -> [AccountBalanceRow]
financialStatementRows types asOf state =
    sortOn
        (\r -> (balanceType r, balanceCode r))
        [ row
        | account <- findAllAccounts (bookChart state)
        , accountType account `elem` types
        , let
            row = balanceRowOf state totals account
        , balanceDebit row /= 0 || balanceCredit row /= 0 || balanceDepth row == 0
        ]
    where
        totals = accountTotals asOf state


-- 総勘定元帳・補助元帳 ------------------------------------------------------

data LedgerRow = LedgerRow {
    ledgerDate :: Day
    , ledgerEntry :: EntryId
    , ledgerAccountCode :: Text
    , ledgerAccountName :: Text
    , ledgerSubaccountName :: Maybe Text
    , ledgerCounterAccounts :: [Text]
    , ledgerDescription :: Text
    , ledgerCounterparty :: Maybe Text
    , ledgerDebit :: Integer
    , ledgerCredit :: Integer
    , ledgerRunningBalance :: Integer
    -- ^ その科目の通常残高側を正とした累計
    }
    deriving stock (Eq, Show)


generalLedger :: BookState -> [LedgerRow]
generalLedger state = concatMap accountRows grouped
    where
        flat =
            sortOn
                (\(entry, line) -> (codeOf line, accountingDate entry, entryId entry, lineNo line))
                [ (entry, line)
                | entry <- postedEntries state
                , line <- journalLines entry
                ]
        grouped = groupBy (\a b -> codeOf (snd a) == codeOf (snd b)) flat
        codeOf line = maybe mempty code (accountOf state line)
        accountRows = snd . mapAccumL step 0
            where
                step running (entry, line) =
                    let
                        amount = minor (toMoney (lineAmount line))
                        normal = maybe Debit deriveNormalSide (accountOf state line)
                        delta = if lineSide line == normal then amount else negate amount
                        running' = running + delta
                        row =
                            LedgerRow
                                (accountingDate entry)
                                (entryId entry)
                                (codeOf line)
                                (maybe mempty name (accountOf state line))
                                (bookLineSubaccountName (bookLineOf state entry line))
                                ( nubOrd
                                    [ maybe mempty name (accountOf state other)
                                    | other <- journalLines entry
                                    , lineSide other /= lineSide line
                                    ]
                                )
                                (description entry)
                                (counterpartyNameOf state line)
                                (if lineSide line == Debit then amount else 0)
                                (if lineSide line == Credit then amount else 0)
                                running'
                    in
                        (running', row)


data SubledgerRow = SubledgerRow {
    subledgerAccountCode :: Text
    , subledgerAccountName :: Text
    , subledgerLabel :: Text
    -- ^ 補助科目名または取引先名
    , subledgerDebit :: Integer
    , subledgerCredit :: Integer
    , subledgerBalance :: Integer
    , subledgerCount :: Int
    , subledgerLastDate :: Maybe Day
    }
    deriving stock (Eq, Show)


subledger :: BookState -> [SubledgerRow]
subledger state =
    sortOn (\r -> (subledgerAccountCode r, subledgerLabel r)) (Map.elems grouped)
    where
        grouped =
            Map.fromListWith
                merge
                [ ((codeOf line, label), rowOf entry line label)
                | entry <- postedEntries state
                , line <- journalLines entry
                , Just label <- [labelOf entry line]
                ]
        codeOf line = maybe mempty code (accountOf state line)
        labelOf entry line =
            case bookLineSubaccountName (bookLineOf state entry line) of
                Just sub -> Just sub
                Nothing -> counterpartyNameOf state line
        rowOf entry line label =
            SubledgerRow
                (codeOf line)
                (maybe mempty name (accountOf state line))
                label
                (if lineSide line == Debit then amount else 0)
                (if lineSide line == Credit then amount else 0)
                (case lineSide line of Debit -> amount; Credit -> negate amount)
                1
                (Just (accountingDate entry))
            where
                amount = minor (toMoney (lineAmount line))
        merge a b =
            a {
                subledgerDebit = subledgerDebit a + subledgerDebit b
                , subledgerCredit = subledgerCredit a + subledgerCredit b
                , subledgerBalance = subledgerBalance a + subledgerBalance b
                , subledgerCount = subledgerCount a + subledgerCount b
                , subledgerLastDate = max (subledgerLastDate a) (subledgerLastDate b)
                }


-- 月次ダッシュボード --------------------------------------------------------

data DashboardView = DashboardView {
    dashboardMonth :: (Integer, Int)
    , dashboardSales :: Integer
    , dashboardExpenses :: Integer
    , dashboardProfit :: Integer
    , dashboardCash :: Integer
    , dashboardReceivables :: Integer
    , dashboardPayables :: Integer
    , dashboardDraftCount :: Int
    , dashboardPendingCount :: Int
    , dashboardPostedThisMonth :: Int
    }
    deriving stock (Eq, Show)


monthlyDashboard :: Day -> BookState -> DashboardView
monthlyDashboard today state =
    DashboardView
        (year, month)
        sales
        expenses
        (sales - expenses)
        (balanceOfCodes ["1011", "1012"])
        (balanceOfCodes ["1021", "1022"])
        (negate (balanceOfCodes ["2011", "2012", "2013"]))
        (length (findDraftEntries (bookLedger state)))
        (length (pendingItems today state))
        (length [entry | entry <- postedEntries state, inMonth entry])
    where
        (year, month, _) = toGregorian today
        inMonth entry = let (y, m, _) = toGregorian (accountingDate entry) in y == year && m == month
        monthLines =
            [ (entry, line)
            | entry <- postedEntries state
            , inMonth entry
            , line <- journalLines entry
            ]
        signedFor types =
            sum
                [ case lineSide line of Debit -> amount; Credit -> negate amount
                | (_, line) <- monthLines
                , maybe False ((`elem` types) . accountType) (accountOf state line)
                , let
                    amount = minor (toMoney (lineAmount line))
                ]
        sales = negate (signedFor [Income])
        expenses = signedFor [Expense]
        totals = accountTotals today state
        balanceOfCodes codes =
            sum
                [ debit - credit
                | account <- findAllAccounts (bookChart state)
                , code account `elem` codes
                , let
                    (debit, credit) = fromMaybe (0, 0) (Map.lookup (accountId account) totals)
                ]


-- 未処理・証憑確認・消込 ----------------------------------------------------

data PendingKind
    = PendingDraft
    | PendingEvidence
    | PendingOverdue
    | PendingUnconfirmedEvidence
    | PendingApproval
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data PendingRow = PendingRow {
    pendingKind :: PendingKind
    , pendingDate :: Maybe Day
    , pendingTitle :: Text
    , pendingDetail :: Text
    , pendingAmount :: Integer
    , pendingEntry :: Maybe EntryId
    }
    deriving stock (Eq, Show)


pendingItems :: Day -> BookState -> [PendingRow]
pendingItems today state = drafts <> missingEvidence <> overdue <> unconfirmed
    where
        drafts =
            [ PendingRow
                PendingDraft
                (Just (accountingDate entry))
                (description entry)
                mempty
                (debitTotal entry)
                (Just (entryId entry))
            | entry <- findDraftEntries (bookLedger state)
            ]
        missingEvidence =
            [ PendingRow
                PendingEvidence
                (Just (accountingDate entry))
                (description entry)
                mempty
                (debitTotal entry)
                (Just (entryId entry))
            | entry <- postedEntries state
            , null (evidenceOf state (entryId entry))
            , not (waivedOf state (entryId entry))
            , reversedBy entry == Nothing
            ]
        overdue =
            [ PendingRow
                PendingOverdue
                (clearingDueDate r)
                (clearingDescription r)
                (fromMaybe mempty (clearingCounterparty r))
                (clearingRemaining r)
                (Just (clearingEntry r))
            | r <- clearingRows today state
            , clearingOverdue r
            ]
        unconfirmed =
            [ PendingRow PendingUnconfirmedEvidence Nothing mempty mempty 0 Nothing
            | evidence <- findAllEvidence (bookEvidence state)
            , evidenceStatus evidence == Current
            , case readField dfAmount evidence of
                UnconfirmedValue _ -> True
                _ -> False
            ]


data EvidenceCheckRow = EvidenceCheckRow {
    evidenceCheckId :: EvidenceId
    , evidenceCheckKind :: Text
    , evidenceCheckStatus :: EvidenceStatus
    , evidenceCheckCounterparty :: Maybe Text
    , evidenceCheckDate :: Maybe Day
    , evidenceCheckAmount :: Maybe Integer
    , evidenceCheckTax :: [(Rational, Integer, Integer)]
    , evidenceCheckConfirmed :: Bool
    , evidenceCheckLinkedCount :: Int
    }
    deriving stock (Eq, Show)


evidenceCheckRows :: BookState -> [EvidenceCheckRow]
evidenceCheckRows state = map rowOf (findAllEvidence (bookEvidence state))
    where
        rowOf evidence =
            EvidenceCheckRow
                (evidenceId evidence)
                (documentKindCode (evidenceKind evidence))
                (evidenceStatus evidence)
                ( counterpartyName . counterpartyContent
                    <$> (evidenceCounterparty evidence >>= flip findCounterparty (bookCounterparties state))
                )
                (confirmedValue (readField dfTransactionDate evidence))
                (minor <$> confirmedValue (readField dfAmount evidence))
                [ (traRate tax, minor (traTaxableAmount tax), minor (traTaxAmount tax))
                | tax <- fromMaybe [] (confirmedValue (readField dfTaxBreakdown evidence))
                ]
                (case readField dfAmount evidence of ConfirmedValue _ -> True; _ -> False)
                ( length
                    [ link
                    | link <- findAllLinks (bookEvidence state)
                    , linkedEvidence link == evidenceId evidence
                    , linkStatus link == Linked
                    ]
                )
        confirmedValue = \case
            ConfirmedValue value -> Just value
            _ -> Nothing


data ClearingRow = ClearingRow {
    clearingDate :: Day
    , clearingLine :: LineId
    , clearingAccountId :: AccountId
    , clearingAccountCode :: Text
    , clearingAccountName :: Text
    , clearingAccountType :: AccountType
    , clearingCounterpartyId :: Maybe CounterpartyId
    , clearingCounterparty :: Maybe Text
    , clearingDescription :: Text
    , clearingOriginal :: Integer
    , clearingRemaining :: Integer
    , clearingDueDate :: Maybe Day
    , clearingOverdue :: Bool
    -- ^ 残高があり、支払期日が @asOf@ より前
    }
    deriving stock (Eq, Show)


clearingEntry :: ClearingRow -> EntryId
clearingEntry r = let LineId entry _ = clearingLine r in entry


-- | 相手の名前。取引先のない明細は摘要で示す。
clearingLabel :: ClearingRow -> Text
clearingLabel r = fromMaybe (clearingDescription r) (clearingCounterparty r)


-- | @asOf@ の時点で残高のある、発生側の未消込明細（期日・会計日の順）。
clearingRows :: Day -> BookState -> [ClearingRow]
clearingRows asOf = filter ((> 0) . clearingRemaining) . openItemRows asOf


{- | @asOf@ の時点の、発生側の未消込明細（決済し終えたものを含む）。消込は適用日が時点以前のものだけを数え、
時点までに取り消された仕訳と反対仕訳は除く（FR-HIS-012、'Query.OpenItemView' と同じ規則）。
-}
openItemRows :: Day -> BookState -> [ClearingRow]
openItemRows asOf state =
    sortOn
        (\r -> (clearingDueDate r, clearingDate r, clearingLine r))
        [ row
        | entry <- posted
        , accountingDate entry <= asOf
        , entryKind entry /= Reversal
        , maybe True (> asOf) (reversedBy entry >>= (`Map.lookup` dates))
        , line <- journalLines entry
        , Just account <- [accountOf state line]
        , openItem account
        , lineSide line == deriveNormalSide account
        , let
            key = LineId (entryId entry) (lineNo line)
            original = minor (toMoney (lineAmount line))
            remaining = original - Map.findWithDefault 0 key settled
            row =
                ClearingRow
                    (accountingDate entry)
                    key
                    (accountId account)
                    (code account)
                    (name account)
                    (accountType account)
                    (lineCounterparty line)
                    (counterpartyNameOf state line)
                    (description entry)
                    original
                    remaining
                    (lineDueDate line)
                    (remaining > 0 && maybe False (< asOf) (lineDueDate line))
        ]
    where
        posted = findPostedEntries (bookLedger state)
        dates = Map.fromList [(entryId e, accountingDate e) | e <- posted]
        settled =
            Map.fromListWith
                (+)
                [ (origination a, minor (toMoney (allocatedAmount a)))
                | c <- findAllClearings (bookClearing state)
                , clearingStatus c == Clearing.Active
                , appliedOn c <= asOf
                , a <- allocationList c
                ]


-- 管理会計 ------------------------------------------------------------------

data ManagementRow = ManagementRow {
    managementLabel :: Text
    , managementSales :: Integer
    , managementExpenses :: Integer
    , managementProfit :: Integer
    , managementCount :: Int
    }
    deriving stock (Eq, Show)


-- | 部門別（未割当を含む）の当月損益。部門がなければ「未割当」1 行になる。
managementRows :: Day -> BookState -> [ManagementRow]
managementRows today state =
    sortOn managementLabel (Map.elems grouped)
    where
        (year, month, _) = toGregorian today
        grouped =
            Map.fromListWith
                merge
                [ (label, rowOf line label)
                | entry <- postedEntries state
                , let
                    (y, m, _) = toGregorian (accountingDate entry)
                , y == year && m == month
                , line <- journalLines entry
                , maybe False ((`elem` [Income, Expense]) . accountType) (accountOf state line)
                , let
                    label = fromMaybe mempty (bookLineDepartment (bookLineOf state entry line))
                ]
        rowOf line label =
            ManagementRow
                label
                (if isIncome then signed else 0)
                (if isIncome then 0 else signed)
                (if isIncome then signed else negate signed)
                1
            where
                amount = minor (toMoney (lineAmount line))
                isIncome = maybe False ((== Income) . accountType) (accountOf state line)
                signed = case (isIncome, lineSide line) of
                    (True, Credit) -> amount
                    (True, Debit) -> negate amount
                    (False, Debit) -> amount
                    (False, Credit) -> negate amount
        merge a b =
            a {
                managementSales = managementSales a + managementSales b
                , managementExpenses = managementExpenses a + managementExpenses b
                , managementProfit = managementProfit a + managementProfit b
                , managementCount = managementCount a + managementCount b
                }


-- 監査表示 ------------------------------------------------------------------

data AuditKind
    = AuditDraft
    | AuditPosted
    | AuditReversed
    | AuditReversal
    | AuditCorrection
    | AuditManual
    | AuditNeedsReview
    deriving stock (Bounded, Enum, Eq, Ord, Show)


data AuditRow = AuditRow {
    auditKind :: AuditKind
    , auditDate :: Day
    , auditEntry :: EntryId
    , auditDescription :: Text
    , auditAmount :: Integer
    , auditEvidenceCount :: Int
    , auditReason :: Maybe Text
    , auditNeedsReview :: Bool
    , auditTechnical :: Text
    -- ^ 詳細ペイン用の技術情報（由来の型など）。前面には出さない
    }
    deriving stock (Eq, Show)


auditRows :: BookState -> [AuditRow]
auditRows state = map rowOf (reverse (allEntries state))
    where
        rowOf entry =
            AuditRow
                kind
                (accountingDate entry)
                (entryId entry)
                (description entry)
                (debitTotal entry)
                (length (evidenceOf state (entryId entry)))
                reason
                needsReview
                (T.show (origin entry))
            where
                (kind, reason) = case (entryStatus entry, reversedBy entry, origin entry) of
                    (Draft, _, _) -> (AuditDraft, Nothing)
                    (_, Just _, _) -> (AuditReversed, Nothing)
                    (_, _, ReversalOf _ r) -> (AuditReversal, Just (reasonToText r))
                    (_, _, CorrectionOf _ r _) -> (AuditCorrection, Just (reasonToText r))
                    (_, _, AdjustmentOf _ _) -> (AuditCorrection, Nothing)
                    (_, _, Manual r) -> (AuditManual, Just (reasonToText r))
                    _ -> (AuditPosted, Nothing)
                needsReview =
                    entryStatus entry == Draft
                        || ( entryStatus entry == Posted
                                && null (evidenceOf state (entryId entry))
                                && not (waivedOf state (entryId entry))
                           )
