-- | 財務画面のプレゼンター：月次・試算表・元帳・BS/PL・未処理・証憑・消込・管理会計・監査。
module Interface.Presenter.Finance.FinanceListSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Period.AddFiscalYear (addFiscalYear)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Period.AddFiscalYear (AddFiscalYearRequest (..))
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book (BookState)
import Domain.Book.Account (Side (..))
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Finance.FinanceList (FinanceTab (..))
import Interface.Presenter.Finance.FinanceList
import Support.AppFixtures

import Domain.Policy qualified as Policy


spec :: Spec
spec = describe "presentFinance" $ do
    it "全タブが見出しと要約を持ち、到達できる" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            screens =
                [ presentFinance Japanese (fromGregorian 2027 2 28) tab "" (committedState c)
                | tab <- [minBound .. maxBound]
                ]
        length screens `shouldBe` 11
        map financeTitle screens `shouldSatisfy` all (not . T.null)
        map financeHeader screens `shouldSatisfy` all (not . null)
        map financeSummary screens `shouldSatisfy` all (T.isInfixOf "円")
    it "試算表は借方合計と貸方合計を示し、監査は要確認を前面に出す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            state = committedState c
            trial = presentFinance Japanese (fromGregorian 2027 2 28) TrialBalanceTab "" state
            audit = presentFinance Japanese (fromGregorian 2027 2 28) AuditTab "" state
        financeSummary trial `shouldSatisfy` T.isInfixOf "借方合計"
        concatMap financeCells (financeRows audit) `shouldSatisfy` any (T.isInfixOf "要確認")
        concatMap financeDetail (financeRows audit) `shouldSatisfy` any (T.isInfixOf "技術情報")
    it "UX-005 集計した日と、その日より後で集計に入らない仕訳の数を示す" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            summaryOn today tab = financeSummary (presentFinance Japanese today tab "" (committedState c))
            before' = fromGregorian 2026 12 25
        summaryOn before' DashboardTab `shouldSatisfy` T.isInfixOf "2026-12-25 時点。この日より後の転記済みの仕訳 1 件"
        summaryOn (fromGregorian 2027 2 28) DashboardTab `shouldSatisfy` T.isSuffixOf "2027-02-28 時点"
        summaryOn before' GeneralLedgerTab `shouldNotSatisfy` T.isInfixOf "時点"
    it "UX-019 names the derived lines of the statements in the language of the screen" $ do
        state <- twoYears
        let
            cellsIn lang tab =
                map
                    T.strip
                    (concatMap financeCells (financeRows (presentFinance lang (fromGregorian 2028 2 28) tab "" state)))
        cellsIn English ProfitLossTab `shouldSatisfy` elem "Net profit or loss"
        cellsIn English BalanceSheetTab `shouldSatisfy` elem "Retained earnings (derived)"
        cellsIn English BalanceSheetTab `shouldNotSatisfy` any (T.isInfixOf "損益")
        cellsIn Japanese BalanceSheetTab `shouldSatisfy` elem "繰越利益（導出）"
        -- 科目の名前は利用者が付けたものなので、言語によらず同じ
        cellsIn English BalanceSheetTab `shouldSatisfy` elem "普通預金"
    it "FR-RPT-004 FR-RPT-005 損益計算書は当期だけを集計し、貸借対照表は前期までの利益を繰越利益に示す" $ do
        state <- twoYears
        let
            day = fromGregorian 2028 2 28
            shown tab = map financeCells (financeRows (presentFinance Japanese day tab "" state))
            named label tab = [last' cells | cells <- shown tab, any ((== label) . T.strip) cells]
            last' = foldl' (\_ cell -> cell) ""
        named "売上高" ProfitLossTab `shouldBe` ["300"]
        named "当期純損益" ProfitLossTab `shouldBe` ["300"]
        named "普通預金" BalanceSheetTab `shouldBe` ["1,000"]
        named "繰越利益（導出）" BalanceSheetTab `shouldBe` ["700"]
        named "当期純損益" BalanceSheetTab `shouldBe` ["300"]
        financeSummary (presentFinance Japanese day ProfitLossTab "" state)
            `shouldSatisfy` T.isInfixOf "2028-01-01"
    it "FR-RPT-005 会計年度の外の日には、損益計算書と貸借対照表を作れないと示す" $ do
        state <- twoYears
        let
            outside = presentFinance Japanese (fromGregorian 2030 1 1) ProfitLossTab "" state
        financeRows outside `shouldBe` []
        financeEmpty outside `shouldSatisfy` T.isInfixOf "会計年度"
    it "絞り込みで件数が減り、空でも見出しは残る" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            state = committedState c
            hit = presentFinance Japanese (fromGregorian 2027 2 28) GeneralLedgerTab "未払金" state
            miss = presentFinance Japanese (fromGregorian 2027 2 28) GeneralLedgerTab "存在しない" state
        financeRows hit `shouldSatisfy` (not . null)
        financeRows miss `shouldBe` []
        financeHeader miss `shouldSatisfy` (not . null)


-- | 2027 年に 700、2028 年に 300 の売上がある帳簿。
twoYears :: IO BookState
twoYears = do
    s <- bookCreated
    y <-
        expectCommitted
            (addFiscalYear (envOn 2) s (AddFiscalYearRequest (fromGregorian 2028 1 1) (fromGregorian 2028 12 31)))
    first' <-
        expectCommitted (recordTransaction (envOn 3) (committedState y) (sale (fromGregorian 2027 3 1) 700))
    committedState
        <$> expectCommitted
            (recordTransaction (envOn 4) (committedState first') (sale (fromGregorian 2028 1 10) 300))
    where
        sale day amount =
            purchase {
                rtDate = day
                , rtDescription = "売上"
                , rtLines = simpleLine Debit "1012" amount :| [simpleLine Credit "4001" amount]
                , rtTreatment = Policy.Expense
                }
