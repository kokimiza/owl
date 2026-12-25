-- | プレゼンター：意味的な差分（owl diff、設計書 6.14.4）。
module Interface.Presenter.History.DiffSpec (spec) where

import Data.Time.LocalTime (utc)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book.Account (AccountType (..))
import Domain.Book.Replay (TransactionError (MissingBookCreation))
import Domain.Shared.Actor (actorNameText)
import Domain.Shared.Id (Id, Kind (KTx))
import Domain.Shared.IdResolution (displayIdAmong)
import Interface.Catalog.Cli.History
import Interface.Catalog.Finance.FinanceList (FinanceText (ElementName), financeText)
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.History.Diff
import Interface.Presenter.History.Log (logFormat)
import Query.Diff (BalanceChange (..), DiffError (..), ElementChange (..), SemanticDiff (..))
import Query.History (HistoryError (..))
import Query.Log (LogError (..))
import Support.Fixtures (mkId)


tx :: Int -> Id 'KTx
tx = mkId


spec :: Spec
spec = describe "FR-HIS-002 6.14.4 presentDiff" $ do
    let
        known = map tx [1, 2]
        format = logFormat utc known [] actorNameText
        say = historyText Japanese
        nothing = SemanticDiff [] [] [] [] Nothing
        header to = say (DiffHeader "v1" to "2027-03-31")
    it "says when nothing differs, and compares with now when B is omitted" $
        presentDiff Japanese format "v1" Nothing "2027-03-31" nothing
            `shouldBe` [header (say DiffNow), say DiffSame]
    it "shows only the sections that differ, with grouped amounts" $
        presentDiff
            Japanese
            format
            "v1"
            (Just "v2")
            "2027-03-31"
            nothing {diffBalances = [BalanceChange "111" "現金" Asset 1000 25000]}
            `shouldBe` [header "v2", say DiffBalances, say (DiffBalance "111" "現金" "1,000" "25,000")]
    it "shows the missing Tx and the changed elements" $
        presentDiff
            Japanese
            format
            "v1"
            Nothing
            "2027-03-31"
            nothing {diffMissing = [tx 2], diffElements = [ElementChange Expense 0 (-500)]}
            `shouldBe` [ header (say DiffNow)
                       , say (DiffMissing 1)
                       , say (DiffMissingTx (displayIdAmong known (tx 2)))
                       , say DiffElements
                       , say (DiffElement (financeText Japanese (ElementName Expense)) "0" "-500")
                       ]
    it "FR-DIF-007 shows the profit with the elements" $
        presentDiff
            Japanese
            format
            "v1"
            Nothing
            "2027-03-31"
            nothing {diffElements = [ElementChange Expense 0 11000], diffProfit = Just (0, -11000)}
            `shouldBe` [ header (say DiffNow)
                       , say DiffElements
                       , say (DiffElement (financeText Japanese (ElementName Expense)) "0" "11,000")
                       , say (DiffProfit "0" "-11,000")
                       ]
    it "UX-012 explains a failure to rebuild the book without showing the names used in the code" $ do
        let
            failures = [UnknownTransaction (tx 9), InvalidTransaction MissingBookCreation]
            texts = [presentDiffError Japanese known (DiffHistory e) | e <- failures]
        [t | t <- texts, name <- ["UnknownTransaction", "InvalidTransaction", "Id ("], name `T.isInfixOf` t]
            `shouldBe` []
        texts `shouldSatisfy` all (not . T.null)
    it "explains a failure to order the history" $
        presentDiffError English known (DiffLog (LogLineage [])) `shouldBe` historyText English LineageText
