-- | 部門階層（設計書 6.24.2、MG6〜MG8）のテスト。
module Domain.Management.DepartmentSpec (spec) where

import Test.Hspec

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Fixture
import Domain.Management.Tags
import Query.DimensionView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
    describe "MG6〜MG8 部門階層" $ do
        it "finds a department by its code or name, ignoring surrounding spaces, closed or not" $ do
            let
                closedState = runM emptyLedger (baseCommands <> [CloseDepartment deptLeaf2 (day 2027 3 31) why])
                foundIn state name = map departmentId (findDepartmentsKnownAs name state)
            foundIn baseState " D1 " `shouldBe` [deptLeaf]
            foundIn baseState "第一営業部　" `shouldBe` [deptLeaf]
            foundIn closedState "D2" `shouldBe` [deptLeaf2]
            foundIn baseState "営業" `shouldBe` []
            foundIn baseState "" `shouldBe` []
        it "returns every department that answers to the name, so that the caller cannot pick one by chance" $ do
            let
                shared =
                    runM
                        emptyLedger
                        (baseCommands <> [RegisterDepartment (mkId 700104) (DepartmentInput "D4" "D1" (day 2026 4 1))])
            map departmentId (findDepartmentsKnownAs "D1" shared) `shouldBe` [deptLeaf, mkId 700104]

        it "MG6 循環する階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptRoot, Just deptLeaf), (deptLeaf, Just deptRoot)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG6 未登録の部門・重複を含む階層は拒否する" $ do
            decide
                (ctxM emptyLedger)
                (AdoptHierarchyVersion (day 2027 4 1) [(mkId 799999, Nothing)] why)
                baseState
                `shouldSatisfy` isLeft'
            decide
                (ctxM emptyLedger)
                ( AdoptHierarchyVersion
                    (day 2027 4 1)
                    [(deptLeaf, Just deptRoot), (deptLeaf, Nothing)]
                    why
                )
                baseState
                `shouldSatisfy` isLeft'

        it "MG7 末端でない部門への割当は転記できない" $ do
            let
                rootTags = tagsA {tagDepartment = Just deptRoot}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [ taggedLine bank Debit 100 rootTags
                                , taggedLine sales Credit 100 rootTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DepartmentUnavailableOnLine 1 deptRoot

        it "MG8 上位部門は配下の合計で、全部門＋未割当は残高に一致する" $ do
            let
                view =
                    departmentRollupView baseState postedTagged range2027 HierarchyAsOfDate sales
            deptReconciles view `shouldBe` True
            deptRollupRows view `shouldContain` [(Just deptRoot, -1000)]
            deptRollupRows view `shouldContain` [(Nothing, -500)]

        it "MG8 現在の階層で組み替えた集計は版を明示する" $ do
            let
                state' =
                    runM
                        postedTagged
                        ( baseCommands
                            <> [ AdoptHierarchyVersion
                                    (day 2027 4 1)
                                    [(deptRoot, Nothing), (deptLeaf, Nothing), (deptLeaf2, Just deptRoot)]
                                    why
                               ]
                        )
                restated =
                    departmentRollupView
                        state'
                        postedTagged
                        range2027
                        (HierarchyRestated (day 2027 4 1))
                        sales
            deptRestated restated `shouldBe` Just (day 2027 4 1)
            deptRollupRows restated `shouldContain` [(Just deptRoot, 0)]

        it "拠点×部門の組合せ集計も残高に一致する" $ do
            let
                rows = officeDepartmentView baseState postedTagged range2027 sales
            odTotal rows `shouldBe` (-1500)
            odRows rows `shouldContain` [((Just office1, Just deptLeaf), -1000)]
