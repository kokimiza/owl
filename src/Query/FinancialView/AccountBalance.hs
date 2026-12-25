-- | 試算表と、科目ごとの残高
module Query.FinancialView.AccountBalance
    ( countPostedAfter
    , AccountBalanceRow (..)
    , accountTotals
    , depthOf
    , balanceRowOf
    , trialBalance
    , allAccountBalances
    )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Data.Map.Strict qualified as Map

import Domain.Book (BookState, bookChart, bookLedger)
import Domain.Book.Account
    ( Account
    , AccountId
    , AccountStatus (..)
    , AccountType (..)
    , Side (..)
    , accountId
    , accountType
    , code
    , deriveNormalBalance
    , deriveNormalSide
    , findAccount
    , findAllAccounts
    , name
    , parent
    , postable
    , status
    )
import Domain.Ledger.Journal
    ( accountingDate
    , findPostedEntries
    , journalLines
    , lineAccount
    , lineAmount
    , lineSide
    )
import Domain.Shared.Money (minor, toMoney)
import Query.FinancialView.Common


-- | @day@ より後の会計日の、転記済みの仕訳の数（@day@ の時点の集計に入らないもの）。
countPostedAfter :: Day -> BookState -> Int
countPostedAfter day state = length [e | e <- findPostedEntries (bookLedger state), accountingDate e > day]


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
        (deriveNormalSide account)
        (maybe mempty name (parent account >>= flip findAccount (bookChart state)))
        debit
        credit
        (deriveNormalBalance account debit credit)
        (status account == Active)
        (postable account)
    where
        (debit, credit) = fromMaybe (0, 0) (Map.lookup (accountId account) totals)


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
