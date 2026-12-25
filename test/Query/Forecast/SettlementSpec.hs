-- | 取引先・区分ごとの決済時期の推定（設計書 6.24.7.2）。
module Query.Forecast.SettlementSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Master.Counterparty (CounterpartyId)
import Query.Forecast
import Query.Forecast.Settlement (isProbabilistic, modelFor, sparseHistories)
import Support.Fixtures (mkId)


-- | 決まった日数の前後 2 日で決済した記録。
settledAround :: Maybe CounterpartyId -> SettlementSegment -> Int -> Int -> [SettlementObservation]
settledAround counterparty segment days count =
    [ SettlementObservation {
        soId = ""
        , soCounterparty = counterparty
        , soSegment = segment
        , soAmount = 100000
        , soDuration = days + i `mod` 5 - 2
        , soSettled = True
        , soCovariates = []
        }
    | i <- [1 .. count]
    ]


itemOf :: Maybe CounterpartyId -> SettlementSegment -> ForecastItem
itemOf counterparty segment =
    ForecastItem {
        fiId = ""
        , fiAmount = 100000
        , fiStartsIn = 0
        , fiAge = 0
        , fiDueIn = 4
        , fiDueBasis = DueRecorded
        , fiCovariates = []
        , fiCounterparty = counterparty
        , fiSegment = segment
        }


-- | 20 日以内に決済する確率。
within20 :: [SettlementObservation] -> ForecastItem -> Maybe Double
within20 history item = (\model -> settleWithin model 0 20 []) <$> modelFor (fitSettlementModels history) item


spec :: Spec
spec = describe "6.24.7.2 FR-MGT-007 settlement models by counterparty" do
    let
        quick = settledAround (Just (mkId 1)) FromCustomers 10 20
        slow = settledAround (Just (mkId 2)) FromCustomers 60 40
        few = settledAround (Just (mkId 3)) FromCustomers 10 19
        suppliers = settledAround (Just (mkId 4)) ToSuppliers 30 25
    it "uses the history of the counterparty when it has 20 settled items" do
        within20 (quick <> slow) (itemOf (Just (mkId 1)) FromCustomers) `shouldSatisfy` maybe False (> 0.9)
        within20 (quick <> slow) (itemOf (Just (mkId 2)) FromCustomers) `shouldSatisfy` maybe False (< 0.1)
        sparseHistories (fitSettlementModels (quick <> slow)) [itemOf (Just (mkId 1)) FromCustomers]
            `shouldBe` []
    it "uses the history of the same kind of counterparty with 19, and says so" do
        let
            history = few <> slow <> suppliers
            models = fitSettlementModels history
            customersOnly = fitSettlementModels (few <> slow)
            item = itemOf (Just (mkId 3)) FromCustomers
        modelFor models item `shouldBe` Map.lookup FromCustomers (segmentModels models)
        modelFor models item `shouldBe` modelFor customersOnly item
        modelFor models item `shouldNotBe` either (const Nothing) Just (wholeModel models)
        sparseHistories models [item, item, itemOf (Just (mkId 2)) FromCustomers]
            `shouldBe` [SparseByCounterparty (mkId 3) 19]
    it "says which records the estimate comes from" do
        let
            scopeOf history item = fst <$> estimateFor (fitSettlementModels history) item
        scopeOf (quick <> slow) (itemOf (Just (mkId 1)) FromCustomers) `shouldBe` Just OwnHistory
        scopeOf (few <> slow) (itemOf (Just (mkId 3)) FromCustomers) `shouldBe` Just SegmentHistory
        scopeOf (few <> slow) (itemOf (Just (mkId 3)) ToSuppliers) `shouldBe` Just WholeHistory
        scopeOf few (itemOf (Just (mkId 3)) FromCustomers) `shouldBe` Nothing
    it "names a counterparty without any settled item" do
        sparseHistories (fitSettlementModels slow) [itemOf (Just (mkId 5)) FromCustomers]
            `shouldBe` [SparseByCounterparty (mkId 5) 0]
    it "uses the whole history for a kind without enough of its own, and says so" do
        let
            history = slow <> settledAround Nothing ToSuppliers 5 3
            models = fitSettlementModels history
            item = itemOf Nothing ToSuppliers
        modelFor models item `shouldBe` either (const Nothing) Just (wholeModel models)
        modelFor models item `shouldNotBe` Nothing
        sparseHistories models [item, itemOf Nothing FromCustomers]
            `shouldBe` [SparseBySegment ToSuppliers 3]
    it "is not probabilistic when no kind has 20 settled items, even if together they do" do
        let
            history = few <> settledAround Nothing ToSuppliers 30 19
            models = fitSettlementModels history
        isProbabilistic models `shouldBe` False
        modelFor models (itemOf (Just (mkId 3)) FromCustomers) `shouldBe` Nothing
    it "does not mix what one counterparty owes and is owed" do
        let
            both =
                settledAround (Just (mkId 6)) FromCustomers 10 20 <> settledAround (Just (mkId 6)) ToSuppliers 60 20
        within20 both (itemOf (Just (mkId 6)) FromCustomers) `shouldSatisfy` maybe False (> 0.9)
        within20 both (itemOf (Just (mkId 6)) ToSuppliers) `shouldSatisfy` maybe False (< 0.1)
