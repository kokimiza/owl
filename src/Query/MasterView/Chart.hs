-- | 科目表の一覧：会計要素別・親子・コード順と、基準日の残高（設計書 11.7、FR-MST-006）。
module Query.MasterView.Chart
    ( ChartSection (..)
    , ChartRow (..)
    , ChartRowKind (..)
    , chartView
    , chartViewWithBalances
    , chartViewOf
    , chartRows
    )
where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Domain.Book (BookState, bookChart, bookLedger)
import Domain.Book.Account
    ( Account
    , AccountCode
    , AccountId
    , AccountStatus (..)
    , AccountType
    , ChartState
    , Side (..)
    , SubaccountId
    , SubaccountRequirement
    , deriveNormalBalance
    , deriveNormalSide
    )
import Domain.Ledger.Journal (signedAmount)
import Domain.Ledger.JournalEntry
    ( accountingDate
    , findPostedEntries
    , isActiveOn
    , journalLines
    , lineAccount
    , lineSubaccount
    , lineTags
    )
import Domain.Management.Tags (TaxTreatment, lineTaxTreatment, tagTax)
import Query.FinancialView (AccountBalanceRow (..), allAccountBalances)

import Domain.Book.Account qualified as Account


data ChartSection = ChartSection {
    sectionElement :: AccountType
    , sectionRows :: [ChartRow]
    }
    deriving stock (Eq, Show)


data ChartRow = ChartRow {
    chartDepth :: Int
    , chartCode :: AccountCode
    , chartName :: Text
    , chartKind :: ChartRowKind
    , chartActive :: Bool
    , chartOwner :: Maybe AccountCode
    -- ^ 補助科目の行のとき、属する勘定科目のコード
    , chartBalance :: Integer
    -- ^ 通常残高側を正とした残高（円）。残高を持たない一覧では 0
    , chartNormalSide :: Maybe Side
    , chartTaxTreatment :: Maybe TaxTreatment
    -- ^ 直近の確定明細の税区分。明細がなければ 'Nothing'（決めつけない）
    , chartPresentation :: Text
    -- ^ 表示区分（親の集計科目名。なければ空）
    }
    deriving stock (Eq, Show)


-- | 集計用の科目・転記できる科目（補助科目の指定）・補助科目。
data ChartRowKind
    = SummaryAccount
    | PostableAccount SubaccountRequirement
    | SubaccountRow
    deriving stock (Eq, Show)


chartView :: ChartState -> [ChartSection]
chartView = chartViewOf Map.empty Map.empty Map.empty Map.empty


{- | 残高・税区分付きの科目表。残高は @asOf@ 以前の確定仕訳、税区分は直近の確定明細から取る。
補助科目の残高はその補助科目の明細だけを集計する。
-}
chartViewWithBalances :: Day -> BookState -> [ChartSection]
chartViewWithBalances asOf state =
    chartViewOf balances subBalances taxByAccount taxBySubaccount (bookChart state)
    where
        balances =
            Map.fromList
                [ (balanceCode row, row) | row <- allAccountBalances asOf state
                ]
        ledger = bookLedger state
        -- 基準日より後に取り消した仕訳も、基準日にはまだ効果を持つ（FR-HIS-012）
        standing =
            [ (accountingDate entry, line)
            | entry <- findPostedEntries ledger
            , isActiveOn ledger asOf entry
            , line <- journalLines entry
            ]
        -- 日付順に上書きし、直近の税区分を残す
        taxByAccount =
            Map.fromList
                [ (lineAccount line, treatment)
                | (_, line) <- sortOn fst standing
                , Just tax <- [tagTax (lineTags line)]
                , let
                    treatment = lineTaxTreatment tax
                ]
        taxBySubaccount =
            Map.fromList
                [ (subaccount, treatment)
                | (_, line) <- sortOn fst standing
                , Just subaccount <- [lineSubaccount line]
                , Just tax <- [tagTax (lineTags line)]
                , let
                    treatment = lineTaxTreatment tax
                ]
        subBalances =
            Map.fromListWith
                (+)
                [ (subaccount, signedAmount line)
                | (_, line) <- standing
                , Just subaccount <- [lineSubaccount line]
                ]


chartViewOf
    :: Map.Map AccountCode AccountBalanceRow
    -> Map.Map SubaccountId Integer
    -> Map.Map AccountId TaxTreatment
    -> Map.Map SubaccountId TaxTreatment
    -> ChartState
    -> [ChartSection]
chartViewOf balances subBalances taxByAccount taxBySubaccount chart =
    [ChartSection e (concatMap (tree Set.empty 0) (roots e)) | e <- [minBound .. maxBound]]
    where
        accounts = Account.findAllAccounts chart
        known = Set.fromList (map Account.accountId accounts)
        children =
            Map.fromListWith (<>) [(p, [a]) | a <- accounts, Just p <- [Account.parent a], Set.member p known]
        -- 親がない（または科目表にない）科目が、その会計要素の根
        roots e =
            byCode
                [ a | a <- accounts, Account.accountType a == e, maybe True (`Set.notMember` known) (Account.parent a)
                ]
        byCode = sortOn Account.code
        -- 親子の循環があっても止まるよう、辿った科目は二度辿らない
        tree :: Set.Set Account.AccountId -> Int -> Account -> [ChartRow]
        tree seen depth a
            | Set.member (Account.accountId a) seen = []
            | otherwise =
                accountRow depth a
                    : map
                        (subaccountRow (depth + 1) a)
                        (sortOn Account.subaccountCode (toList (Account.subaccountsOf a)))
                        <> concatMap
                            (tree (Set.insert (Account.accountId a) seen) (depth + 1))
                            (byCode (fromMaybe [] (Map.lookup (Account.accountId a) children)))
        accountRow depth a =
            ChartRow
                depth
                (Account.code a)
                (Account.name a)
                (if Account.postable a then PostableAccount (Account.subaccountRequirement a) else SummaryAccount)
                (Account.status a == Active)
                Nothing
                (maybe 0 balanceAmount (Map.lookup (Account.code a) balances))
                (Just (deriveNormalSide a))
                (Map.lookup (Account.accountId a) taxByAccount)
                (maybe mempty balancePresentation (Map.lookup (Account.code a) balances))
        subaccountRow depth owner sub =
            ChartRow
                depth
                (Account.subaccountCode sub)
                (Account.subaccountName sub)
                SubaccountRow
                (Account.subaccountStatus sub == Active)
                (Just (Account.code owner))
                (deriveNormalBalance owner debitPositive 0)
                (Just (deriveNormalSide owner))
                (Map.lookup (Account.subaccountId sub) taxBySubaccount)
                (Account.name owner)
            where
                debitPositive = Map.findWithDefault 0 (Account.subaccountId sub) subBalances


chartRows :: ChartState -> [ChartRow]
chartRows = concatMap sectionRows . chartView
