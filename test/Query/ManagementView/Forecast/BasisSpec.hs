-- | 予測の根拠：期日のみなし方と、推定に使った記録（設計書 6.24.7.1・6.24.7.2）。
module Query.ManagementView.Forecast.BasisSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Calendar (Day, addDays)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Event (DomainEvent (CounterpartyEvent))
import Domain.Management.Tags (emptyLineTags)
import Domain.Master.Counterparty
import Query.Forecast
import Query.ManagementView
import Query.ManagementView.Forecast.Due
import Support.Fixtures (day, mkId, reason)
import Support.ManagementFixtures


cash, receivable, sales :: AccountId
cash = mkId 1
receivable = mkId 2
sales = mkId 4


accounts :: [DomainEvent]
accounts =
    accountEvents 1 "1011" "現金" Asset False
        <> accountEvents 2 "1021" "売掛金" Asset True
        <> accountEvents 4 "4001" "売上高" Income False


sold :: Int -> Day -> Maybe CounterpartyId -> Integer -> Maybe Day -> [DomainEvent]
sold n on counterparty amount due =
    postedEntryEventsDetailed
        n
        on
        "売上"
        [ (receivable, Debit, amount, emptyLineTags, counterparty, due)
        , (sales, Credit, amount, emptyLineTags, Nothing, Nothing)
        ]


-- | 立ってから 20 日で全額を回収した売上を、2026 年の 1 月 1 日から 5 日おきに。
collections :: Int -> CounterpartyId -> Int -> [DomainEvent]
collections base counterparty count =
    concat
        [ sold (base + i) on (Just counterparty) 1000 (Just (addDays 30 on))
            <> postedEntryEventsDetailed
                (base + 300 + i)
                (addDays 20 on)
                "回収"
                [ (cash, Debit, 1000, emptyLineTags, Nothing, Nothing)
                , (receivable, Credit, 1000, emptyLineTags, Just counterparty, Nothing)
                ]
            <> [clearingEvent (base + 600 + i) receivable (addDays 20 on) [(base + i, 1, base + 300 + i, 2, 1000)]]
        | i <- [1 .. count]
        , let
            on = addDays (5 * fromIntegral i) (day 2026 1 1)
        ]


first', second, third :: CounterpartyId
first' = mkId 11
second = mkId 12
third = mkId 13


reportOf :: [DomainEvent] -> ForecastReport
reportOf events = forecastReport (day 2027 3 1) defaultSelection (stateOf (accounts <> events) :: BookState)


named :: [DomainEvent]
named = [counterpartyEvent first' "同名商店", counterpartyEvent second "同名商店", counterpartyEvent third "別の店"]


rowOf :: EstimateRow -> (Maybe Text, SettlementSegment, EstimateScope, Int, Int, Integer)
rowOf row = (esCounterparty row, esSegment row, esScope row, esSettled row, esItems row, esTotal row)


spec :: Spec
spec = describe "6.24.7 FR-MGT-007 the basis of a forecast" do
    describe "assumed due dates" do
        let
            terms =
                usualTerms
                    [ (FromCustomers, Just first', day 2027 1 1, day 2027 1 11)
                    , (FromCustomers, Just first', day 2027 1 1, day 2027 1 16)
                    , (FromCustomers, Just first', day 2027 1 1, day 2027 3 2)
                    , (FromCustomers, Just second, day 2027 1 1, day 2027 1 31)
                    , (FromCustomers, Nothing, day 2027 1 1, day 2027 2 10)
                    ]
            assumed segment counterparty = dueOrAssumed terms segment counterparty (day 2027 4 1) Nothing
        it "keeps a recorded due date" do
            dueOrAssumed terms FromCustomers (Just first') (day 2027 4 1) (Just (day 2027 4 3))
                `shouldBe` (day 2027 4 3, DueRecorded)
        it "follows the usual time of the counterparty, then of its kind, then 28 days, and says which" do
            assumed FromCustomers (Just first') `shouldBe` (day 2027 4 16, DueByCounterparty)
            assumed FromCustomers (Just third) `shouldBe` (day 2027 5 1, DueBySegment)
            assumed FromCustomers Nothing `shouldBe` (day 2027 5 1, DueBySegment)
            assumed ToSuppliers (Just first') `shouldBe` (day 2027 4 29, DueByDefault)
        it "counts from the day a claim arose, so that an old one does not stay four weeks ahead forever" do
            let
                old = reportOf (sold 100 (day 2026 6 1) Nothing 5000 Nothing)
                new = reportOf (sold 100 (day 2027 2 25) Nothing 5000 Nothing)
            map snd (frBaseline old) `shouldBe` replicate 12 5000
            map snd (frBaseline new) `shouldBe` replicate 3 0 <> replicate 9 5000
            frAssumedDues old `shouldBe` [(DueByDefault, 1, 5000)]
        it "reports nothing assumed when every due date is recorded" do
            frAssumedDues (reportOf (sold 100 (day 2027 2 25) Nothing 5000 (Just (day 2027 3 31))))
                `shouldBe` []
    describe "records behind the settlement times" do
        it "tells counterparties of the same name apart, by their own records" do
            let
                report =
                    reportOf
                        ( named
                            <> collections 1000 first' 20
                            <> collections 3000 second 5
                            <> sold 5001 (day 2027 2 20) (Just first') 3000 (Just (day 2027 3 20))
                            <> sold 5002 (day 2027 2 20) (Just second) 2000 (Just (day 2027 3 20))
                        )
                rows = map rowOf (frEstimates report)
            map (\(_, a, b, c, d, e) -> (a, b, c, d, e)) rows
                `shouldBe` [ (FromCustomers, OwnHistory, 20, 1, 3000)
                           , (FromCustomers, SegmentHistory, 25, 1, 2000)
                           ]
            -- 同じ名前には識別子を添える
            let
                names = [name | (Just name, _, _, _, _, _) <- rows]
            map (T.isPrefixOf "同名商店 CP-") names `shouldBe` [True, True]
            nubOrd names `shouldBe` names
        it "keeps the records of a counterparty whose name was changed" do
            let
                renamed =
                    CounterpartyEvent
                        ( CounterpartyChanged
                            first'
                            (CounterpartyInput "新しい名前" Nothing Nothing Nothing Nothing (pure Customer))
                            (reason "社名の変更")
                        )
                report =
                    reportOf
                        ( named
                            <> collections 1000 first' 20
                            <> [renamed]
                            <> sold 5001 (day 2027 2 20) (Just first') 3000 (Just (day 2027 3 20))
                        )
            map rowOf (frEstimates report) `shouldBe` [(Just "新しい名前", FromCustomers, OwnHistory, 20, 1, 3000)]
        it "gives no records when the forecast is not probabilistic" do
            frEstimates (reportOf (named <> sold 5001 (day 2027 2 20) (Just first') 3000 Nothing)) `shouldBe` []
