-- | 部門階層の版の採用（FR-MGT-002、MG6）。
module Application.Command.Management.AdoptHierarchySpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Application.Command.Env
import Application.Command.Management.AdoptHierarchy
import Application.Port.Management.AdoptHierarchy
import Application.Port.Resolve.Error (RequestError (..))
import Domain.Book (bookManagement)
import Domain.Book.State (BookState)
import Domain.Management
import Support.AppFixtures
import Support.Classification


spec :: Spec
spec = describe "adoptHierarchy" do
    it "FR-MGT-002 places every department: the ones not named are at the top" do
        (s, _) <- withDepartments
        c <-
            expectCommitted
                (adoptHierarchy (envOn 2) s (AdoptHierarchyRequest openedOn [("営業", Just "本部")] "組織図"))
        placesOn openedOn (committedState c)
            `shouldMatchList` [("本部", Nothing), ("営業", Just "本部"), ("開発", Nothing)]
    it
        "MG8 keeps the place of a department the next version does not name, and keeps the earlier version"
        do
            (s, _) <- withDepartments
            c <-
                expectCommitted
                    (adoptHierarchy (envOn 2) s (AdoptHierarchyRequest openedOn [("営業", Just "本部")] "組織図"))
            d <-
                expectCommitted
                    (adoptHierarchy (envOn 3) (committedState c) (AdoptHierarchyRequest later [("開発", Just "本部")] "改組"))
            placesOn later (committedState d)
                `shouldMatchList` [("本部", Nothing), ("営業", Just "本部"), ("開発", Just "本部")]
            placesOn openedOn (committedState d)
                `shouldMatchList` [("本部", Nothing), ("営業", Just "本部"), ("開発", Nothing)]
    it "MG6 refuses a cycle, a department named twice, and a day that already has a version" do
        (s, _) <- withDepartments
        let
            adopt n state parents = adoptHierarchy (envOn n) state (AdoptHierarchyRequest openedOn parents "組織図")
        adopt 2 s [("営業", Just "本部"), ("本部", Just "営業")] `shouldSatisfy` isRejected
        adopt 2 s [("営業", Just "本部"), ("S", Nothing)] `shouldSatisfy` isRejected
        c <- expectCommitted (adopt 2 s [("営業", Just "本部")])
        adopt 3 (committedState c) [("営業", Nothing)] `shouldSatisfy` isRejected
    it "reports every department that does not exist" do
        (s, _) <- withDepartments
        requestErrors
            (adoptHierarchy (envOn 2) s (AdoptHierarchyRequest openedOn [("総務", Just "経理")] "組織図"))
            `shouldBe` [UnknownDepartment "総務", UnknownDepartment "経理"]
    where
        later = fromGregorian 2027 4 1


placesOn :: Day -> BookState -> [(Text, Maybe Text)]
placesOn day state =
    [ (nameOf department, nameOf <$> parent)
    | Just version <- [hierarchyAt day management]
    , (department, parent) <- Map.toList (hierarchyParents version)
    ]
    where
        management = bookManagement state
        nameOf i = foldMap (departmentName . departmentContent) (findDepartment i management)
