-- | 科目ごとの軸の要否（FR-MGT-001、MG2）。
module Application.Command.Chart.RequireAxisSpec (spec) where

import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Chart.RequireAxis
import Application.Command.Env
import Application.Port.Chart.RequireAxis
import Application.Port.Resolve.Error (RequestError (..))
import Application.Port.Resolve.Input (AxisRequest (..))
import Domain.Book (bookChart)
import Domain.Book.Account (axisRequirements, findAllAccounts)
import Domain.Management.Tags (Axis (..), AxisRequirement (..))
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "requireAxis" do
    it "MG2 records the requirement for one account only, and only when it changes" do
        s <- withDimension
        c <- expectCommitted (requireAxis (envOn 2) s (request "5110"))
        filter (not . Map.null) (map axisRequirements (findAllAccounts (bookChart (committedState c))))
            `shouldBe` [Map.singleton DepartmentAxis AxisRequired]
        requireAxis (envOn 3) (committedState c) (request "5110") `shouldSatisfy` isRejected
    it "reports an account that does not exist" do
        s <- withDimension
        requestErrors (requireAxis (envOn 2) s (request "9999")) `shouldBe` [UnknownAccountCode "9999"]
    where
        request account = RequireAxisRequest account DepartmentAxisRequest AxisRequired "部門別の予算"
