-- | 分析軸の値の追加（FR-MGT-001、MG3）。
module Application.Command.Management.AddDimensionValueSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Management.AddDimensionValue
import Application.Port.Management.AddDimensionValue
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "addDimensionValue" do
    it "FR-MGT-001 adds a second value and keeps the first" do
        s <- withDimension
        c <-
            expectCommitted
                (addDimensionValue (envOn 2) s (AddDimensionValueRequest "製品" "B" "製品 B" openedOn Nothing))
        [map valueCode (Map.elems (dimensionValues d)) | d <- findAllDimensions (managementOf c)]
            `shouldSatisfy` \found -> map length found == [2] && all (`elem` concat found) ["A", "B"]
    it "refuses a code the axis already has, and dates in the wrong order" do
        s <- withDimension
        addDimensionValue (envOn 2) s (AddDimensionValueRequest "製品" "A" "別" openedOn Nothing)
            `shouldSatisfy` isRejected
        addDimensionValue
            (envOn 2)
            s
            (AddDimensionValueRequest "製品" "B" "B" openedOn (Just (fromGregorian 2026 12 31)))
            `shouldSatisfy` isRejected
    it "reports an axis that does not exist" do
        s <- withDimension
        requestErrors
            (addDimensionValue (envOn 2) s (AddDimensionValueRequest "案件" "A" "A" openedOn Nothing))
            `shouldBe` [UnknownReference "案件"]
