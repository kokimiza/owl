-- | 部門の登録（FR-MGT-002）。
module Application.Command.Management.RegisterDepartmentSpec (spec) where

import Control.Arrow ((&&&))
import Test.Hspec

import Application.Command.Error (AppError (..))
import Application.Command.Management.RegisterDepartment
import Application.Port.Management.RegisterDepartment
import Domain.Book (BookError (..), bookManagement)
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "registerDepartment" do
    it "FR-MGT-002 adds a department that is open from its first day" do
        (s, ids) <- withDepartments
        length ids `shouldBe` 3
        map
            (departmentClosedOn &&& departmentOpenedOn . departmentContent)
            (findAllDepartments (bookManagement s))
            `shouldBe` replicate 3 (Nothing, openedOn)
    it "refuses a code in use" do
        (s, _) <- withDepartments
        fmap (const ()) (registerDepartment (envOn 2) s (RegisterDepartmentRequest "S" "別の営業" openedOn))
            `shouldBe` Left (Rejected [BookManagementError (DuplicateDepartmentCode "S")])
