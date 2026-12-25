-- | 財務画面のプレゼンター：月次・試算表・元帳・BS/PL・未処理・証憑・消込・管理会計・監査。
module Interface.Presenter.Finance.FinanceListSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Application.Command.Env (Committed (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Finance.FinanceList (FinanceTab (..))
import Interface.Presenter.Finance.FinanceList
import Support.AppFixtures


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
    it "絞り込みで件数が減り、空でも見出しは残る" $ do
        c <- expectCommitted . (\s -> recordTransaction (envOn 2) s purchase) =<< bookCreated
        let
            state = committedState c
            hit = presentFinance Japanese (fromGregorian 2027 2 28) GeneralLedgerTab "未払金" state
            miss = presentFinance Japanese (fromGregorian 2027 2 28) GeneralLedgerTab "存在しない" state
        financeRows hit `shouldSatisfy` (not . null)
        financeRows miss `shouldBe` []
        financeHeader miss `shouldSatisfy` (not . null)
