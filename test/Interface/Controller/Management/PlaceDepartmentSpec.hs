-- | 部門の入力欄からの詰め替え（FR-MGT-002）。
module Interface.Controller.Management.PlaceDepartmentSpec (spec) where

import Data.Either (isLeft)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Application.Port.Management.AdoptHierarchy (AdoptHierarchyRequest (..))
import Interface.Controller.Management.PlaceDepartment
import Support.AppFixtures (filled)


spec :: Spec
spec = describe "placeDepartmentRequest" do
    it "FR-MGT-002 moves one department, or puts it at the top when nothing is above it" do
        placeDepartmentRequest (filled (fields "DPT-2") [(PlaceDepartmentReason, "改組")])
            `shouldBe` Right (AdoptHierarchyRequest day [("DPT-1", Just "DPT-2")] "改組")
        placeDepartmentRequest (filled (fields "") [(PlaceDepartmentReason, "改組")])
            `shouldBe` Right (AdoptHierarchyRequest day [("DPT-1", Nothing)] "改組")
    it "names a day it cannot read" $
        placeDepartmentRequest (filled (fields "") [(PlaceDepartmentFrom, "いつか")]) `shouldSatisfy` isLeft
    where
        day = fromGregorian 2027 4 1
        fields parent = placeDepartmentFields "DPT-1" parent day
