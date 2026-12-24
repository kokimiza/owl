-- | 意味的差分（owl diff、設計書 6.14.4）。
module Query.DiffSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Book.CreateBook (createBook)
import Application.Command.Transaction.RecordTransaction (recordTransaction)
import Application.Port.Transaction.RecordTransaction (RecordTransactionRequest (..))
import Domain.Book hiding (createBook)
import Domain.Book.Account (AccountType (..), Side (..))
import Domain.Event (DomainEvent)
import Domain.Shared.Reason (reasonToText)
import Query.Diff
import Query.History (RecordedAt (..))
import Query.Log (LogEntry (..))
import Support.AppFixtures (createRequest, payment, purchase, simpleLine)
import Support.Fixtures (expectRight)
import Support.History (History (..), commit, recording)

import Domain.Policy qualified as Policy


-- | 帳簿の作成・機材の購入（未払金 100,000 円）・その一部の支払（60,000 円）。
bought :: IO [(TxHeader, [DomainEvent])]
bought = do
    h <- recording \r -> do
        _ <- commit r "create book" \e s -> createBook e s createRequest
        _ <- commit r "purchase" \e s -> recordTransaction e s purchase
        _ <- commit r "payment" \e s -> recordTransaction e s payment
        pure ()
    pure [(header, toList events) | (header, events) <- historyTxs h]


spec :: Spec
spec = describe "FR-DIF-001 6.14.4 意味的差分" do
    let
        asOf = fromGregorian 2027 12 31
    it "AC-036 FR-DIF-002 FR-DIF-008 lists the Txs B has and A lacks, with their kinds and reasons" $ do
        history <- bought
        (created, purchased, paid) <- case map (txId . fst) history of
            [a, b, c] -> pure (a, b, c)
            other -> expectationFailure ("three Txs, got " <> show (length other)) *> fail "three Txs"
        d <- expectRight "the diff" (semanticDiff asOf history (AtTransaction created) Nothing)
        map logTx (diffAdded d) `shouldBe` [purchased, paid]
        concatMap (map reasonToText . logReasons) (diffAdded d) `shouldContain` ["事業用の機材として資産計上"]
        diffMissing d `shouldBe` []
    it "AC-037 FR-DIF-006 FR-DIF-007 shows the balances before and after, by account and by element" $ do
        history <- bought
        created <- case history of
            (h, _) : _ -> pure (txId h)
            [] -> expectationFailure "a Tx" *> fail "a Tx"
        d <- expectRight "the diff" (semanticDiff asOf history (AtTransaction created) Nothing)
        [(changeCode c, changeBefore c, changeAfter c) | c <- diffBalances d]
            `shouldMatchList` [("1111", 0, 100000), ("2012", 0, 40000), ("1012", 0, -60000)]
        diffElements d `shouldMatchList` [ElementChange Asset 0 40000, ElementChange Liability 0 40000]
    it "shows the Txs A has and B lacks as missing records, not as reversals" $ do
        history <- bought
        (created, purchased, paid) <- case map (txId . fst) history of
            [a, b, c] -> pure (a, b, c)
            _ -> expectationFailure "three Txs" *> fail "three Txs"
        d <-
            expectRight
                "the diff"
                (semanticDiff asOf history (AtTransaction paid) (Just (AtTransaction purchased)))
        diffMissing d `shouldBe` [paid]
        diffAdded d `shouldBe` []
        [(changeCode c, changeBefore c, changeAfter c) | c <- diffBalances d]
            `shouldMatchList` [("2012", 40000, 100000), ("1012", -60000, 0)]
        created `shouldNotBe` paid
    it "shows nothing between a state and itself" $ do
        history <- bought
        d <-
            expectRight "the diff" (semanticDiff asOf history (AtTime (read "2099-01-01 00:00:00 UTC")) Nothing)
        d `shouldBe` SemanticDiff [] [] [] [] Nothing
    it "FR-DIF-007 shows the profit before and after, only when it changed" $ do
        h <- recording \r -> do
            _ <- commit r "create book" \e s -> createBook e s createRequest
            _ <- commit r "supplies" \e s ->
                recordTransaction
                    e
                    s
                    purchase {
                        rtLines = simpleLine Debit "5110" 11000 :| [simpleLine Credit "2012" 11000]
                        , rtTreatment = Policy.Expense
                        }
            pure ()
        let
            history = [(header, toList events) | (header, events) <- historyTxs h]
        created <- case history of
            (first, _) : _ -> pure (txId first)
            [] -> expectationFailure "a Tx" *> fail "a Tx"
        d <- expectRight "the diff" (semanticDiff asOf history (AtTransaction created) Nothing)
        diffProfit d `shouldBe` Just (0, -11000)
        bare <- bought
        none <- case bare of
            (first, _) : _ -> expectRight "the diff" (semanticDiff asOf bare (AtTransaction (txId first)) Nothing)
            [] -> expectationFailure "a Tx" *> fail "a Tx"
        diffProfit none `shouldBe` Nothing
    it "FR-DIF-002 FR-DIF-010 names the records each added Tx touched, so they can be traced" $ do
        history <- bought
        created <- case history of
            (first, _) : _ -> pure (txId first)
            [] -> expectationFailure "a Tx" *> fail "a Tx"
        d <- expectRight "the diff" (semanticDiff asOf history (AtTransaction created) Nothing)
        map (null . logRecords) (diffAdded d) `shouldBe` [False, False]
