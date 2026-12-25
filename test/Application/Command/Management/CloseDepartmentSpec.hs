-- | 部門の閉鎖（FR-MGT-002、MG7）。
module Application.Command.Management.CloseDepartmentSpec (spec) where

import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Command.Env
import Application.Command.Management.CloseDepartment
import Application.Port.Management.CloseDepartment
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "closeDepartment" do
    it "FR-MGT-002 closes one department, by its name or its short ID" do
        (s, ids) <- withDepartments
        lastId <- firstOf (reverse ids)
        c <- expectCommitted (closeDepartment (envOn 2) s (request "営業"))
        d <- expectCommitted (closeDepartment (envOn 3) (committedState c) (request lastId))
        [ departmentName (departmentContent x)
          | x <- findAllDepartments (managementOf d)
          , departmentClosedOn x == Just end
          ]
            `shouldMatchList` ["営業", "開発"]
        closeDepartment (envOn 4) (committedState d) (request "営業") `shouldSatisfy` isRejected
    it "refuses a day before the department opened" do
        (s, _) <- withDepartments
        closeDepartment (envOn 2) s (CloseDepartmentRequest "営業" (fromGregorian 2026 12 31) "統合")
            `shouldSatisfy` isRejected
    it "reports a department that does not exist" do
        (s, _) <- withDepartments
        requestErrors (closeDepartment (envOn 2) s (request "総務")) `shouldBe` [UnknownDepartment "総務"]
    where
        end = fromGregorian 2027 6 30
        request name = CloseDepartmentRequest name end "統合"
