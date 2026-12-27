-- | 分析軸・値・割当（設計書 6.24.1、MG1〜MG5）のテスト。
module Domain.Management.DimensionSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec
import Test.QuickCheck hiding (reason)

import Data.Map.Strict qualified as Map

import Domain.Book.Account hiding (applyEvent, decide)
import Domain.Ledger.Journal hiding (applyEvent, decide, management, offices)
import Domain.Management
import Domain.Management.Fixture
import Domain.Management.Tags
import Query.DimensionView
import Support.Fixtures
import Support.LedgerFixtures

import Domain.Book.Account qualified as Account
import Domain.Ledger.Journal qualified as Journal


spec :: Spec
spec = do
    describe "MG1 分析軸の集計" $ do
        it "MG1 軸ごとの合計（未割当含む）は勘定科目の残高に等しい" $ do
            let
                view = dimensionView baseState postedTagged range2027 (CustomAxis dimId)
            dvReconciles view `shouldBe` True
            dvTotal view `shouldBe` dvLedgerTotal view
            dvRows view
                `shouldContain` [(CustomKey dimId valA, 0, [LineId (eid 1) 1, LineId (eid 1) 2])]
            -- 借方正の符号付き合計：売上科目だけ見ると -1500
            let
                salesView =
                    dimensionViewForAccount baseState postedTagged range2027 (CustomAxis dimId) sales
            dvTotal salesView `shouldBe` (-1500)
            map (\(k, n, _) -> (k, n)) (dvRows salesView)
                `shouldMatchList` [(CustomKey dimId valA, -1000), (UnassignedKey, -500)]

        it "MG1 性質：割当のある明細とない明細を混ぜても合計が一致する" $
            checkCoverage $
                forAll (choose (1, 100000 :: Integer)) $ \n ->
                    forAll (choose (1, 100000 :: Integer)) $ \m ->
                        cover 30 (n > m) "tagged larger"
                            $ cover 30 (n < m) "untagged larger"
                            $ let
                                ledger =
                                    givenWith
                                        (ctxWithManagement baseState offices stdChart)
                                        [ CreateDraft
                                            (eid 1)
                                            ( draft
                                                (day 2027 2 10)
                                                "a"
                                                [ taggedLine bank Debit n tagsA
                                                , taggedLine sales Credit n tagsA
                                                ]
                                            )
                                        , Post (eid 1) []
                                        , CreateDraft
                                            (eid 2)
                                            (draft (day 2027 2 11) "b" [line bank Debit m, line sales Credit m])
                                        , Post (eid 2) []
                                        ]
                                view =
                                    dimensionViewForAccount
                                        baseState
                                        ledger
                                        range2027
                                        DepartmentAxis
                                        sales
                              in
                                dvReconciles view && dvTotal view == negate (n + m)

    describe "MG2 必須の軸" $ do
        it "MG2 Required の軸が欠けた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales (CustomAxis dimId) AxisRequired why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            (draft (day 2027 2 10) "x" [line bank Debit 100, line sales Credit 100])
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` RequiredAxisMissing 2 (CustomAxis dimId)

        it "MG2 NotUsed の軸に割り当てた明細は転記できない" $ do
            let
                chart =
                    either
                        (error . show)
                        (Account.applyEvent stdChart)
                        ( Account.decide
                            (const (AccountUsage True False))
                            (SetAxisRequirement sales DepartmentAxis AxisNotUsed why)
                            stdChart
                        )
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices chart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 2 10)
                                "x"
                                [line bank Debit 100, taggedLine sales Credit 100 tagsA]
                            )
                        ]
            Journal.decide
                (ctxWithManagement baseState offices chart)
                (Post (eid 1) [])
                ledger
                `shouldRejectWith` AxisNotUsedOnLine 2 DepartmentAxis

    describe "MG3 値の有効期間と停止" $ do
        it "MG3 会計日に有効でない値は転記できない（境界日は有効）" $ do
            let
                earlyTags = tagsA {tagCustom = Map.singleton dimId valB}
                ledger =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 3 31)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        ]
            Journal.decide (ctxWithManagement baseState offices stdChart) (Post (eid 1) []) ledger
                `shouldRejectWith` DimensionValueUnavailable 1 dimId valB
            -- validFrom 当日は有効
            let
                ok =
                    givenWith
                        (ctxWithManagement baseState offices stdChart)
                        [ CreateDraft
                            (eid 1)
                            ( draft
                                (day 2027 4 1)
                                "x"
                                [ taggedLine bank Debit 100 earlyTags
                                , taggedLine sales Credit 100 earlyTags
                                ]
                            )
                        , Post (eid 1) []
                        ]
            length (findPostedEntries ok) `shouldBe` 1

        it "MG3 使用停止した軸の値は新規転記に使えないが過去の割当は解決できる" $ do
            let
                stopped = runM postedTagged (baseCommands <> [DeactivateDimension dimId why])
                view = dimensionViewForAccount stopped postedTagged range2027 (CustomAxis dimId) sales
            dvReconciles view `shouldBe` True
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(CustomKey dimId valA, -1000)]

    describe "MG4 割当の変更" $ do
        it "MG4 再分類は金額・科目を変えず、変更前と理由を残す" $ do
            let
                newTags = tagsA {tagDepartment = Just deptLeaf2}
                state' =
                    either
                        (error . show)
                        (foldl' applyEvent baseState)
                        ( decide
                            (ctxM postedTagged)
                            (ReassignLineTags (eid 1) 2 newTags (reason "付替え"))
                            baseState
                        )
                view = dimensionViewForAccount state' postedTagged range2027 DepartmentAxis sales
            map (\(k, n, _) -> (k, n)) (dvRows view)
                `shouldContain` [(DepartmentKey deptLeaf2, -1000)]
            dvLedgerTotal view `shouldBe` (-1500)
            case dvHistory view of
                [h] -> do
                    tagBefore h `shouldBe` tagsA
                    tagAfter h `shouldBe` newTags
                other -> expectationFailure ("history: " <> show other)

        it "J9 MG4 付け替えた後の取消・訂正は、今の割当を引き継ぎ、軸ごとの合計を0に戻す" $ do
            let
                moved = tagsA {tagDepartment = Just deptLeaf2}
                state' =
                    runM postedTagged (baseCommands <> [ReassignLineTags (eid 1) n moved why | n <- [1, 2]])
                context' = ctxWithManagement state' offices stdChart
                corrected =
                    (draft (day 2027 2 20) "訂正" [line bank Debit 700, line sales Credit 700]) {
                        diOrigin = CorrectionOf (eid 1) why (mkId 90 :| [])
                        }
                departmentsAfter command = do
                    events <- expectRight "a decision" (Journal.decide context' command postedTagged)
                    let
                        ledger = foldl' Journal.applyEvent postedTagged events
                        view = dimensionViewForAccount state' ledger range2027 DepartmentAxis sales
                    reversal <- expectJust "a reversal" (findEntry (eid 3) ledger)
                    map lineTags (journalLines reversal) `shouldBe` [moved, moved]
                    -- 転記の記録は変えない
                    fmap (map lineTags . journalLines) (findEntry (eid 1) ledger) `shouldBe` Just [tagsA, tagsA]
                    pure [(k, n) | (k, n, _) <- dvRows view, k /= UnassignedKey]
            reversed <- departmentsAfter (Reverse (eid 1) (eid 3) (day 2027 2 20) why)
            reversed `shouldBe` [(DepartmentKey deptLeaf2, 0)]
            replaced <- departmentsAfter (Correct [eid 3] (eid 4) corrected)
            replaced `shouldBe` [(DepartmentKey deptLeaf2, 0)]

        it "MG4 下書き・存在しない明細の再分類は拒否する" $ do
            decide (ctxM postedTagged) (ReassignLineTags (eid 99) 1 tagsA why) baseState
                `shouldSatisfy` isLeft'
            decide (ctxM postedTagged) (ReassignLineTags (eid 1) 99 tagsA why) baseState
                `shouldSatisfy` isLeft'

    describe "MG5 財務報告への不干渉" $ do
        it "MG5 割当の有無で科目残高は変わらない" $ do
            deriveNetByAccount postedTagged
                `shouldBe` Map.fromList [(bank, 1500), (sales, -1500)]
