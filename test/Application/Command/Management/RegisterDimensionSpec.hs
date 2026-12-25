-- | 分析軸の登録（FR-MGT-001）。
module Application.Command.Management.RegisterDimensionSpec (spec) where

import Test.Hspec

import Application.Command.Error (AppError (..))
import Application.Command.Management.RegisterDimension
import Application.Port.Management.RegisterDimension
import Domain.Book (BookError (..))
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "registerDimension" do
    it "FR-MGT-001 adds an axis with no values" do
        s <- bookCreated
        c <- expectCommitted (registerDimension (envOn 2) s (RegisterDimensionRequest "製品"))
        [(dimensionName d, null (dimensionValues d)) | d <- findAllDimensions (managementOf c)]
            `shouldBe` [("製品", True)]
    it "refuses a blank name" do
        s <- bookCreated
        fmap (const ()) (registerDimension (envOn 2) s (RegisterDimensionRequest " "))
            `shouldBe` Left (Rejected [BookManagementError BlankDimensionName])
