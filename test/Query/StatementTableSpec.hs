-- | 確定しない財務諸表の表（FR-RPT-002）。
module Query.StatementTableSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env (Committed (..))
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book (emptyBookState)
import Domain.Reporting
import Query.StatementTable
import Support.AppFixtures


spec :: Spec
spec = describe "FR-RPT-002 財務諸表の表" $ do
    it "balances the debits and credits of the top rows, and counts drafts only when asked" $ do
        c <-
            expectCommitted . (\s -> recordTransaction (envOn 2) s purchase {rtPost = False}) =<< bookCreated
        let
            totals basis = do
                (rows, _) <- expectResolved (statementTable TrialBalance asOf basis (committedState c))
                let
                    top = filter ((== 0) . statementDepth) rows
                pure (sum (map statementDebit top), sum (map statementCredit top))
        totals PostedOnly `shouldReturn` (0, 0)
        totals IncludingDrafts `shouldReturn` (100000, 100000)
    it "has no table without a record" $
        statementTable TrialBalance asOf PostedOnly emptyBookState `shouldBe` Left InvalidReportRange
    where
        asOf = AsOfDay (fromGregorian 2027 12 31)
