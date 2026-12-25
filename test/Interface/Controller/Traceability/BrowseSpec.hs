-- | 説明の画面（設計書 6.13・11.7）：関係をたどり、来た順に戻る。
module Interface.Controller.Traceability.BrowseSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (findIndex)
import Data.Maybe (isJust)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (bookChart, bookLedger)
import Domain.Book.Account (accountId, findAccountByCode)
import Domain.Ledger.Journal (entryId, findPostedEntries)
import Domain.Reporting (ReportRange (..))
import Domain.Shared.Ref (EntityRef (..))
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Traceability.Browse
import Interface.Presenter.Traceability.Explain
import Query.Traceability
import Support.Fixtures (expectJust, expectRight)
import Support.History (History (..), richHistory)


spec :: Spec
spec = describe "6.13 FR-TRC-011 FR-TRC-013 説明の画面" $ do
    it "FR-TRC-011 explains every posted journal with at least one record to follow" $ do
        history <- richHistory
        projection <- projected history
        let
            state = historyState history
            entries = findPostedEntries (bookLedger state)
        length entries `shouldSatisfy` (> 0)
        for_ entries \e -> do
            let
                rows =
                    presentExplainRows Japanese state projection (RecordSubject (EntityNode (RefJournal (entryId e))))
            rows `shouldSatisfy` any (isJust . rowTarget)
    it "FR-TRC-013 explains a balance by the journal lines that make it up" $ do
        history <- richHistory
        projection <- projected history
        let
            state = historyState history
        account <- expectJust "the cash account" (findAccountByCode "1012" (bookChart state))
        let
            rows =
                presentExplainRows
                    Japanese
                    state
                    projection
                    (BalanceSubject (accountId account) (AsOfDay (fromGregorian 2099 12 31)))
        [() | Just (EntityNode (RefLine _)) <- map rowTarget rows] `shouldSatisfy` (not . null)
    it "follows the selected relation and comes back to the row it left" $ do
        history <- richHistory
        projection <- projected history
        let
            state = historyState history
            rowsOf = presentExplainRows Japanese state projection
        entry <-
            expectJust "a posted journal" (lookup 0 (zip [0 :: Int ..] (findPostedEntries (bookLedger state))))
        let
            subject = RecordSubject (EntityNode (RefJournal (entryId entry)))
            rows = rowsOf subject
            start = startTrail subject
        linked <- expectJust "a row with a target" (findIndex (isJust . rowTarget) rows)
        let
            chosen = moveTrail linked rows start
            followed = followTrail rows chosen
        followed `shouldNotBe` chosen
        backTrail followed `shouldBe` Just chosen
        backTrail start `shouldBe` Nothing
        -- 先のない行では動かない
        plainRow <- expectJust "a row without a target" (findIndex (not . isJust . rowTarget) rows)
        let
            resting = moveTrail plainRow rows start
        followTrail rows resting `shouldBe` resting
        T.null (T.concat (map rowText rows)) `shouldBe` False
    it "keeps the selection inside the rows" $ do
        let
            rows = [ExplainRow "a" Nothing, ExplainRow "b" Nothing]
        history <- richHistory
        account <- expectJust "an account" (findAccountByCode "1012" (bookChart (historyState history)))
        let
            start = startTrail (BalanceSubject (accountId account) (AsOfDay (fromGregorian 2027 1 1)))
        moveTrail 10 rows start `shouldBe` moveTrail 1 rows start
        moveTrail (-10) rows (moveTrail 1 rows start) `shouldBe` start
        moveTrail 1 [] start `shouldBe` start
    where
        projected history =
            expectRight
                "projection"
                (projectTrace [(header, toList events) | (header, events) <- historyTxs history])
