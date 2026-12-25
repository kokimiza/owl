{- | 記録を読むコマンドの構文（設計書 11.2）：一覧・検索・未確定の確認・残高・報告・法定保存・保存先。

引数を値に分けるだけで、識別子の解決と照会は 'Interface.Controller.Book.Listing' が行う。
構文に合わなければ 'Nothing'（呼び出し側が使い方を示す）。どのコマンドも帳簿を変えない。
-}
module Interface.Cli.Listing
    ( Listing (..)
    , ScheduleDetail (..)
    , RecordQuery (..)
    , MasterTable (..)
    , SubaccountScope (..)
    , ItemQuery (..)
    , StatementKind (..)
    , StatementQuery (..)
    , listing
    )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Text.Read (readMaybe)

import Data.Text qualified as T

import Domain.Book.Account (AccountType (..))
import Interface.Cli.Args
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
    | -- | 定期取引の一覧と、処理していない回。基準の日
      RecurringList (Maybe Day)
    | -- | 一つの定期取引の条件と回ごとの仕訳
      RecurringOf Text (Maybe Day)
    | -- | 期首の取崩しの予定。基準の日
      ReversalList (Maybe Day)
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


{- | 記録を読むコマンド。帳簿のフォルダと操作を返す。ほかのコマンド（記録する操作など）なら外側が 'Nothing'、
読むコマンドだが構文に合わなければ内側が 'Nothing'。
-}
listing :: [String] -> Maybe (Maybe (FilePath, Listing))
listing = \case
    "find" : rest -> Just (find rest)
    "review" : rest -> Just (bare ReviewList rest)
    "items" : rest -> Just (items rest)
    "recurring" : "show" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of"] rest
        [target] <- Just (positional a)
        (book,) . RecurringOf (T.pack target) <$> optionalDay "--as-of" a
    "recurring" : "list" : rest -> Just (datedList RecurringList rest)
    "recurring" : rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (datedList RecurringList rest)
    "reversal" : "list" : rest -> Just (datedList ReversalList rest)
    "reversal" : rest | all ("--" `isPrefixOf`) (take 1 rest) -> Just (datedList ReversalList rest)
    "schedule" : "show" : rest -> Just do
        (book, a) <- parsed ["--all", "--compare"] [] ["--as-of", "--csv", "--payment"] rest
        [target] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        detail <- case (flags a, lookup "--payment" (valued a), lookup "--csv" (valued a)) of
            ([], Nothing, Nothing) -> Just ComingPayments
            (["--all"], Nothing, Nothing) -> Just WholeSchedule
            (["--compare"], Nothing, Nothing) -> Just ComparedSchedule
            ([], Just one, Nothing) ->
                OnePayment <$> ((Left <$> readMaybe one) <|> (Right <$> optionalDay "--payment" a >>= traverse id))
            ([], Nothing, Just file) -> Just (ScheduleFile file)
            _ -> Nothing
        pure (book, LoanSchedule (T.pack target) asOf detail)
    "schedule" : "apportionments" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of", "--counterparty"] rest
        guard (null (positional a))
        asOf <- optionalDay "--as-of" a
        pure (book, Apportionments asOf (text "--counterparty" a))
    "schedule" : "apportionment" : rest -> Just do
        (book, a) <- parsed [] [] ["--number", "--as-of", "--csv"] rest
        [target] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        wanted <- traverse readMaybe (lookup "--number" (valued a))
        pure (book, ApportionmentOf (T.pack target) wanted asOf (lookup "--csv" (valued a)))
    "schedule" : rest -> Just do
        (book, a) <- parsed [] [] ["--as-of", "--counterparty"] rest
        guard (null (positional a))
        asOf <- optionalDay "--as-of" a
        pure (book, LoanSchedules asOf (text "--counterparty" a))
    "account" : rest -> accounts rest
    "master" : "list" : rest -> Just (masters rest)
    "master" : "office" : rest -> master OfficeTable OfficeNode rest
    "master" : "counterparty" : rest -> master CounterpartyTable CounterpartyNode rest
    "master" : "template" : rest -> master TemplateTable TemplateNode rest
    "period" : "list" : rest -> Just (bare FiscalPeriods rest)
    "tax" : "list" : rest -> Just (bare TaxAssessments rest)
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
        datedList wanted rest = do
            (book, a) <- parsed [] [] ["--as-of"] rest
            [] <- Just (positional a)
            (book,) . wanted <$> optionalDay "--as-of" a
        records kind = \case
            "list" : rest -> Just (recordList kind rest)
            "show" : rest -> Just (single (OneRecord [kind]) rest)
            _ -> Nothing
        master table kind = \case
            "list" : rest -> Just (bare (MasterRows table) rest)
            "show" : rest -> Just (single (OneRecord [kind]) rest)
            _ -> Nothing


bare :: Listing -> [String] -> Maybe (FilePath, Listing)
bare result args = do
    (book, a) <- parsed [] [] [] args
    guard (null (positional a))
    pure (book, result)


single :: (Text -> Listing) -> [String] -> Maybe (FilePath, Listing)
single make args = do
    (book, a) <- parsed [] [] [] args
    [target] <- Just (positional a)
    pure (book, make (T.pack target))


optional :: (Maybe Text -> Listing) -> [String] -> Maybe (FilePath, Listing)
optional make args = do
    (book, a) <- parsed [] [] [] args
    target <- case positional a of
        [] -> Just Nothing
        [one] -> Just (Just (T.pack one))
        _ -> Nothing
    pure (book, make target)


-- | 条件のオプション。金額は円。日付は @--date@ か @--from@・@--to@ のどちらか。
recordOptions :: [String]
recordOptions = ["--date", "--from", "--to", "--amount", "--account", "--counterparty", "--text"]


recordQuery :: [NodeKind] -> Args -> Maybe RecordQuery
recordQuery kinds a = do
    exact <- optionalDay "--date" a
    from <- optionalDay "--from" a
    to <- optionalDay "--to" a
    guard (isNothing exact || isNothing from && isNothing to)
    guard (ordered from to)
    amount <- optionalNumber "--amount" a
    pure
        ( RecordQuery
            kinds
            (maybe from Just exact)
            (maybe to Just exact)
            amount
            (text "--account" a)
            (text "--counterparty" a)
            (text "--text" a)
        )


recordList :: NodeKind -> [String] -> Maybe (FilePath, Listing)
recordList kind args = do
    (book, a) <- parsed [] [] recordOptions args
    guard (null (positional a))
    query <- recordQuery [kind] a
    pure (book, Records query)


-- | @owl find@。条件がなければ帳簿のすべてを並べてしまうので、一つ以上を求める。
find :: [String] -> Maybe (FilePath, Listing)
find args = do
    (book, a) <- parsed [] ["--kind"] recordOptions args
    guard (null (positional a))
    kinds <- traverse (`lookup` kindWords) (many "--kind" a)
    query <- recordQuery kinds a
    guard (query /= RecordQuery [] Nothing Nothing Nothing Nothing Nothing Nothing)
    pure (book, Records query)
    where
        kindWords =
            [ ("evidence", EvidenceNode)
            , ("observation", ObservationNode)
            , ("event", FactNode)
            , ("policy", PolicyNode)
            , ("assessment", AssessmentNode)
            , ("decision", DecisionNode)
            , ("journal", JournalNode)
            , ("clearing", ClearingNode)
            , ("reconciliation", ReconciliationNode)
            , ("asset", ResourceNode)
            , ("import", ImportNode)
            , ("account", AccountNode)
            , ("subaccount", SubaccountNode)
            , ("close", CloseNode)
            , ("report", ReportNode)
            , ("office", OfficeNode)
            , ("counterparty", CounterpartyNode)
            , ("template", TemplateNode)
            ]


ordered :: Maybe Day -> Maybe Day -> Bool
ordered from to = and ((<=) <$> from <*> to)


optionalNumber :: String -> Args -> Maybe (Maybe Integer)
optionalNumber name a = traverse readMaybe (lookup name (valued a))


items :: [String] -> Maybe (FilePath, Listing)
items args = do
    (book, a) <-
        parsed ["--overdue", "--all"] [] ["--account", "--counterparty", "--as-of", "--at"] args
    guard (null (positional a))
    asOf <- optionalDay "--as-of" a
    pure
        ( book
        , OpenItems
            ( ItemQuery
                (text "--account" a)
                (text "--counterparty" a)
                (flag "--overdue" a)
                asOf
                (text "--at" a)
                (flag "--all" a)
            )
        )


accounts :: [String] -> Maybe (Maybe (FilePath, Listing))
accounts = \case
    "list" : rest -> Just (accountRows rest)
    "tree" : rest -> Just (accountRows rest)
    "show" : rest -> Just (single (OneRecord [AccountNode]) rest)
    "balance" : rest -> Just do
        (book, a) <- parsed ["--all-subaccounts"] [] ["--as-of", "--subaccount"] rest
        [account] <- Just (positional a)
        asOf <- optionalDay "--as-of" a
        scope <- case (flag "--all-subaccounts" a, text "--subaccount" a) of
            (True, Nothing) -> Just EachSubaccount
            (False, Just sub) -> Just (OneSubaccount sub)
            (False, Nothing) -> Just WholeAccount
            (True, Just _) -> Nothing
        pure (book, AccountBalance (T.pack account) asOf scope)
    "subaccount" : "list" : rest -> Just (single Subaccounts rest)
    "subaccount" : "show" : rest -> Just (single (OneRecord [SubaccountNode]) rest)
    _ -> Nothing


accountRows :: [String] -> Maybe (FilePath, Listing)
accountRows args = do
    (book, a) <- parsed [] [] ["--element"] args
    guard (null (positional a))
    element <- traverse (`lookup` elements) (lookup "--element" (valued a))
    pure (book, AccountRows element)
    where
        elements =
            [ ("asset", Asset)
            , ("liability", Liability)
            , ("equity", Equity)
            , ("income", Income)
            , ("expense", Expense)
            ]


masters :: [String] -> Maybe (FilePath, Listing)
masters = \case
    "accounts" : rest -> accountRows rest
    table : rest
        | Just wanted <- lookup table tables -> bare (MasterRows wanted) rest
    _ -> Nothing
    where
        tables = [("office", OfficeTable), ("counterparty", CounterpartyTable), ("template", TemplateTable)]


-- | 引数なしは未解決の一覧、観測の識別子だけならその候補。ほかは記録する操作として読む。
matches :: [String] -> Maybe (Maybe (FilePath, Listing))
matches args = case parsed [] [] [] args of
    Just (book, a)
        | [] <- positional a -> Just (Just (book, UnresolvedObservations))
        | [target] <- positional a
        , "OBS-" `T.isPrefixOf` T.pack target ->
            Just (Just (book, MatchesFor (T.pack target)))
    _ -> Nothing


statementKinds :: [(String, StatementKind)]
statementKinds =
    [ ("tb", TrialBalanceTable)
    , ("bs", BalanceSheetTable)
    , ("pl", IncomeStatementTable)
    , ("journal", JournalTable)
    , ("ledger", LedgerTable)
    ]


{- | 確定していない報告の表示。期間は会計期間か日付で指定する。貸借対照表・試算表・元帳は @--as-of@ の時点（元帳はその日までの記録）、
損益計算書は期間を要る。元帳は科目を要る。
-}
statements :: StatementKind -> [String] -> Maybe (FilePath, Listing)
statements kind args = do
    (book, a) <-
        parsed
            ["--include-drafts" | kind /= LedgerTable]
            []
            (["--period", "--from", "--to", "--at"] <> ["--as-of" | pointInTime])
            args
    account <- case (kind, positional a) of
        (LedgerTable, [one]) -> Just (Just (T.pack one))
        (LedgerTable, _) -> Nothing
        (_, []) -> Just Nothing
        _ -> Nothing
    from <- optionalDay "--from" a
    to <- optionalDay "--to" a
    asOf <- optionalDay "--as-of" a
    let
        period = text "--period" a
        dated = isJust from || isJust to
    guard (length (filter id [isJust period, dated, isJust asOf]) <= 1)
    guard (ordered from to)
    -- 貸借対照表は時点の表なので、始まりの日を受け付けない
    guard (kind /= BalanceSheetTable || isNothing from)
    pure
        ( book
        , Statements
            ( StatementQuery
                kind
                period
                from
                (maybe to Just asOf)
                (text "--at" a)
                (flag "--include-drafts" a)
                account
            )
        )
    where
        pointInTime = kind `elem` [TrialBalanceTable, BalanceSheetTable, LedgerTable]


-- | @owl close <期間> | --year <年度> --dry-run@。承認（@--ack@）は確定するときに付けるので受け付けない。
closingCheck :: [String] -> Maybe (FilePath, Listing)
closingCheck args = do
    (book, a) <- parsed ["--dry-run"] [] ["--year"] args
    target <- case (positional a, text "--year" a) of
        ([period], Nothing) -> Just (Left (T.pack period))
        ([], Just year) -> Just (Right year)
        _ -> Nothing
    pure (book, ClosingCheck target)


preservation :: [String] -> Maybe (FilePath, Listing)
preservation args = do
    (book, a) <- parsed [] [] ["--evidence", "--period"] args
    guard (null (positional a))
    pure (book, PreservationStatus (text "--evidence" a) (text "--period" a))


rules :: [String] -> Maybe (FilePath, Listing)
rules args = do
    (book, a) <- parsed [] [] ["--show"] args
    guard (null (positional a))
    pure (book, LegalRules (text "--show" a))
