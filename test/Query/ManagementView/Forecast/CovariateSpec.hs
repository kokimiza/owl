-- | 決済時期の説明変数（設計書 6.24.7.2、FR-MGT-009）。
module Query.ManagementView.Forecast.CovariateSpec (spec) where

import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Event (DomainEvent)
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty (CounterpartyId)
import Query.ManagementView.Forecast.Covariate
import Query.ManagementView.Forecast.Input (receivablesAndPayables, settlementHistoryOn)
import Query.ManagementView.Selection (defaultSelection)
import Support.Fixtures (day, mkId)
import Support.ManagementFixtures

import Query.Forecast qualified as Forecast


cash, receivable, sales :: AccountId
cash = mkId 1
receivable = mkId 2
sales = mkId 3


customer, another :: CounterpartyId
customer = mkId 11
another = mkId 12


-- | 1 万円の売上（期日は 2 月末）を、2 月 20 日に 4 千円、4 月 10 日に残りを回収した。
book :: BookState
book = bookWith []


bookWith :: [DomainEvent] -> BookState
bookWith more =
    stateOf $
        accountEvents 1 "1011" "現金" Asset False
            <> accountEvents 2 "1021" "売掛金" Asset True
            <> accountEvents 3 "4001" "売上高" Income False
            <> [counterpartyEvent customer "得意先", counterpartyEvent another "別の得意先"]
            <> sold 101 (day 2027 1 31) customer 10000 (Just (day 2027 2 28))
            <> collected 201 (day 2027 2 20) 4000
            <> collected 202 (day 2027 4 10) 6000
            <> more


sold :: Int -> Day -> CounterpartyId -> Integer -> Maybe Day -> [DomainEvent]
sold n on counterparty amount due =
    postedEntryEventsDetailed
        n
        on
        "売上"
        [ (receivable, Debit, amount, emptyLineTags, Just counterparty, due)
        , (sales, Credit, amount, emptyLineTags, Nothing, Nothing)
        ]


collected :: Int -> Day -> Integer -> [DomainEvent]
collected n on amount =
    postedEntryEventsDetailed
        n
        on
        "回収"
        [ (cash, Debit, amount, emptyLineTags, Nothing, Nothing)
        , (receivable, Credit, amount, emptyLineTags, Just customer, Nothing)
        ]
        <> [clearingEvent (n + 100) receivable on [(101, 1, n, 2, amount)]]


arisen :: Arisen
arisen =
    Arisen {
        arisenOn = day 2027 1 31
        , arisenAmount = 100000
        , arisenDue = Just (day 2027 3 2)
        , arisenOwed = False
        , arisenWith = Just customer
        }


covariates :: Arisen -> [Double]
covariates = covariatesAt (day 2027 12 31)


covariatesAt :: Day -> Arisen -> [Double]
covariatesAt asOf = settlementCovariates (counterpartyPast book items) asOf
    where
        items = receivablesAndPayables defaultSelection book (day 2027 12 31)


-- | 延滞していた額の対数と、一部だけの決済があったか。
pastOn :: Day -> [Double]
pastOn on = drop 5 (covariates arisen {arisenOn = on})


spec :: Spec
spec = describe "6.24.7.2 FR-MGT-009 settlement covariates" do
    it "gives the size, the agreed months and the quarter of a claim" do
        take 5 (covariates arisen) `shouldBe` [0, 1, 0, 0, 0]
        take 2 (covariates arisen {arisenAmount = 1000000, arisenDue = Just (day 2027 4 1)})
            `shouldBe` [1, 2]
        take 2 (covariates arisen {arisenAmount = 1000}) `shouldBe` [-2, 1]
        [ take 3 (drop 2 (covariates arisen {arisenOn = day 2027 month 1, arisenDue = Nothing}))
          | month <- [3, 4, 9, 10]
          ]
            `shouldBe` [[0, 0, 0], [1, 0, 0], [0, 1, 0], [0, 0, 1]]
    it "treats a claim without a due date as due in a month" do
        take 2 (covariates arisen {arisenDue = Nothing}) `shouldBe` [0, 1]
    it "knows what was overdue on the day, from the day after the due date until it was collected" do
        map (take 1 . pastOn) [day 2027 2 28, day 2027 3 1, day 2027 4 9, day 2027 4 10]
            `shouldBe` [[0], [0.8], [0.8], [0]]
    it "knows a partial collection only from the day it happened" do
        map (drop 1 . pastOn) [day 2027 2 19, day 2027 2 20, day 2027 12 1] `shouldBe` [[0], [1], [1]]
    it "does not subtract a collection before the due date from what else is overdue" do
        let
            older = bookWith (sold 102 (day 2027 1 5) customer 5000 (Just (day 2027 1 31)))
            items = receivablesAndPayables defaultSelection older (day 2027 12 31)
            overdueOn on =
                take
                    1
                    (drop 5 (settlementCovariates (counterpartyPast older items) (day 2027 12 31) arisen {arisenOn = on}))
        map overdueOn [day 2027 1 31, day 2027 2 1, day 2027 2 28] `shouldBe` [[0], [0.8], [0.8]]
    it "does not call a collection in full a partial one" do
        let
            paid = bookWith (sold 103 (day 2027 1 5) another 10000 Nothing <> cleared)
            cleared =
                postedEntryEventsDetailed
                    203
                    (day 2027 1 20)
                    "回収"
                    [ (cash, Debit, 10000, emptyLineTags, Nothing, Nothing)
                    , (receivable, Credit, 10000, emptyLineTags, Just another, Nothing)
                    ]
                    <> [clearingEvent 303 receivable (day 2027 1 20) [(103, 1, 203, 2, 10000)]]
            items = receivablesAndPayables defaultSelection paid (day 2027 12 31)
        drop
            5
            ( settlementCovariates
                (counterpartyPast paid items)
                (day 2027 12 31)
                arisen {arisenWith = Just another, arisenOn = day 2027 3 1}
            )
            `shouldBe` [0, 0]
    it "does not look at anything after the day it is asked, even for a claim that is still to arise" do
        drop 5 (covariatesAt (day 2027 2 10) arisen {arisenOn = day 2027 3 15}) `shouldBe` [0, 0]
        drop 5 (covariatesAt (day 2027 3 10) arisen {arisenOn = day 2027 5 15}) `shouldBe` [0.8, 1]
    it "keeps counterparties, and what is owed and is due, apart" do
        drop 5 (covariates arisen {arisenOn = day 2027 3 15, arisenWith = Just another}) `shouldBe` [0, 0]
        drop 5 (covariates arisen {arisenOn = day 2027 3 15, arisenOwed = True}) `shouldBe` [0, 0]
        drop 5 (covariates arisen {arisenOn = day 2027 3 15, arisenWith = Nothing}) `shouldBe` [0, 0]
    it "uses for a settled item what was known when it arose, not that it was late" do
        let
            items = receivablesAndPayables defaultSelection book (day 2027 12 31)
        map
            Forecast.soCovariates
            (settlementHistoryOn (counterpartyPast book items) book (day 2027 12 31) items)
            `shouldBe` [[-1, 1, 0, 0, 0, 0, 0]]
