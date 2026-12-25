-- | 分析軸の使用停止（FR-MGT-001、MG3）。
module Application.Command.Management.DeactivateDimensionSpec (spec) where

import Test.Hspec

import Application.Command.Env
import Application.Command.Management.DeactivateDimension
import Application.Port.Management.DeactivateDimension
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "deactivateDimension" do
    it "FR-MGT-001 stops an axis with its reason, and only once" do
        s <- withDimension
        c <- expectCommitted (deactivateDimension (envOn 2) s (DeactivateDimensionRequest "製品" "使わない"))
        [() | DimensionInactive _ <- map dimensionStatus (findAllDimensions (managementOf c))]
            `shouldBe` [()]
        deactivateDimension (envOn 3) (committedState c) (DeactivateDimensionRequest "製品" "もう一度")
            `shouldSatisfy` isRejected
    it "needs a reason" do
        s <- withDimension
        requestErrors (deactivateDimension (envOn 2) s (DeactivateDimensionRequest "製品" ""))
            `shouldBe` [EmptyReason "reason"]
