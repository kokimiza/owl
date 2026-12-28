{- | 予算予実の読み取りモデル（設計書 6.24.5、FR-MGT-005）。

金額は通常残高側を正とし、収益は貸方・費用は借方が正になる。
差異の好ましさは区分で決め、全体の達成率は符号付き単純合計では作らない。
-}
module Query.BudgetVarianceViewSpec (spec) where

import Data.Maybe (listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Management (BudgetCellKey (..))
import Domain.Management.Tags
    ( AppliedRate (..)
    , BudgetId
    , DepartmentId
    , LineTags (..)
    , LineTax (..)
    , PartyRegistration (..)
    , RateBasis (..)
    , TaxTreatment (..)
    , emptyLineTags
    )
import Query.BudgetVarianceView
import Support.Fixtures (expectJust, mkId)
import Support.ManagementFixtures


sales, rent, cash :: AccountId
sales = mkId 720001
rent = mkId 720002
cash = mkId 720003


deptSales, deptAdmin :: DepartmentId
deptSales = mkId 720101
deptAdmin = mkId 720102


budget1 :: BudgetId
budget1 = mkId 720201


tagsSales, tagsAdmin :: LineTags
tagsSales = emptyLineTags {tagDepartment = Just deptSales}
tagsAdmin = emptyLineTags {tagDepartment = Just deptAdmin}


-- | 売上（収益・営業部）と家賃（費用・管理部）の予算と実績、前年実績。
fixture :: BookState
fixture =
    stateOf $
        accountEvents 720001 "4001" "売上高" Income False
            <> accountEvents 720002 "5113" "地代家賃" Expense False
            <> accountEvents 720003 "1011" "現金" Asset False
            <> [ departmentEvent deptSales "S" "営業部"
               , departmentEvent deptAdmin "A" "管理部"
               , budgetEvent
                    budget1
                    "当初予算"
                    [ (BudgetCellKey sales (period 2026 1) tagsSales, 1000000)
                    , (BudgetCellKey sales (period 2026 2) tagsSales, 1000000)
                    , (BudgetCellKey rent (period 2026 1) tagsAdmin, 300000)
                    , (BudgetCellKey rent (period 2026 2) tagsAdmin, 300000)
                    ]
               ]
            -- 前年同月（2025-01）の売上 800,000
            <> postedEntryEvents
                720301
                (fromGregorian 2025 1 20)
                "前年売上"
                [(cash, Debit, 800000, emptyLineTags), (sales, Credit, 800000, tagsSales)]
            -- 2026-01 売上 1,200,000（税区分付き明細でも予算セルに集まる）
            <> postedEntryEvents
                720302
                (fromGregorian 2026 1 20)
                "売上"
                [ (cash, Debit, 1200000, emptyLineTags)
                ,
                    ( sales
                    , Credit
                    , 1200000
                    , tagsSales {
                        tagTax =
                            Just
                                ( LineTax
                                    StandardRated
                                    (Just (AppliedRate (1 / 10) RateStated))
                                    (Just True)
                                    Nothing
                                    RegistrationUnconfirmed
                                )
                        }
                    )
                ]
            -- 2026-01 家賃 330,000（予算超過）
            <> postedEntryEvents
                720303
                (fromGregorian 2026 1 25)
                "家賃"
                [(rent, Debit, 330000, tagsAdmin), (cash, Credit, 330000, emptyLineTags)]
            -- 2026-02 売上 900,000
            <> postedEntryEvents
                720304
                (fromGregorian 2026 2 20)
                "売上"
                [(cash, Debit, 900000, emptyLineTags), (sales, Credit, 900000, tagsSales)]


rowOf :: BudgetVarianceView -> AccountId -> Int -> IO BudgetVarianceRow
rowOf view account month =
    expectJust
        ("a row for month " <> show month)
        ( listToMaybe
            [ r
            | r <- bvvRows view
            , bcAccount (bvrCell r) == account
            , bcPeriod (bvrCell r) == period 2026 month
            ]
        )


subject :: IO BudgetVarianceView
subject = expectJust "the variance view of budget 1" (budgetVarianceView fixture budget1 Nothing False)


spec :: Spec
spec = describe "budgetVarianceView（予算予実）" do
    it "通常残高側を正とし、科目・部門・版・期間を持つ" do
        view <- subject
        salesJan <- rowOf view sales 1
        rentJan <- rowOf view rent 1
        bvvEditionLabel view `shouldBe` "当初予算"
        bvvEditionIndex view `shouldBe` 0
        bvvEditionCount view `shouldBe` 1
        bvrAccountName salesJan `shouldBe` "売上高"
        bvrDepartmentName salesJan `shouldBe` Just "営業部"
        bvrNormalSide salesJan `shouldBe` Credit
        -- 収益は貸方が正：実績 1,200,000、差異 +200,000、達成率 120%
        bvrActual salesJan `shouldBe` 1200000
        bvrVariance salesJan `shouldBe` 200000
        bvrAchievementRatio salesJan `shouldBe` Just (6 / 5)
        bvrVarianceRatio salesJan `shouldBe` Just (1 / 5)
        -- 費用は借方が正：実績 330,000、差異 +30,000
        bvrActual rentJan `shouldBe` 330000
        bvrVariance rentJan `shouldBe` 30000
    it "差異の好ましさは収益と費用で逆になる" do
        view <- subject
        rows <- traverse (uncurry (rowOf view)) [(sales, 1), (rent, 1), (sales, 2)]
        map bvrFavorability rows `shouldBe` [FavorableVariance, UnfavorableVariance, UnfavorableVariance]
        favorabilityOf (Just Expense) 0 `shouldBe` OnBudgetVariance
        favorabilityOf (Just Asset) 100 `shouldBe` NeutralVariance
        favorabilityOf Nothing (-100) `shouldBe` NeutralVariance
    it "累計・残予算・着地見込み・前年同月を持つ" do
        view <- subject
        salesJan <- rowOf view sales 1
        salesFeb <- rowOf view sales 2
        bvrCumulativeBudget salesFeb `shouldBe` 2000000
        bvrCumulativeActual salesFeb `shouldBe` 2100000
        -- 残予算 = 年間予算 2,000,000 - 累計実績 2,100,000
        bvrRemainingBudget salesFeb `shouldBe` (-100000)
        -- 着地見込み = 累計実績 + 残期間の予算（ここでは残期間なし）
        bvrLandingForecast salesFeb `shouldBe` 2100000
        bvrPriorYearActual salesJan `shouldBe` 800000
        bvrPriorYearActual salesFeb `shouldBe` 0
    it "区分別集計は収益と費用を混ぜた単純合計にしない" do
        view <- subject
        let
            totals = bvvCategoryTotals view
            income = [t | t <- totals, bctType t == Just Income]
            expense = [t | t <- totals, bctType t == Just Expense]
        map bctBudget income `shouldBe` [2000000]
        map bctActual income `shouldBe` [2100000]
        map bctAchievementRatio income `shouldBe` [Just (21 / 20)]
        map bctBudget expense `shouldBe` [600000]
        map bctActual expense `shouldBe` [330000]
        -- 予算にない現金セルの実績は行に残るが、区分集計は資産として別に立つ
        map bctType totals `shouldContain` [Just Asset]
    it "予算が0の行では比率を作らない" do
        view <- subject
        let
            cashRows = [r | r <- bvvRows view, bcAccount (bvrCell r) == cash]
        cashRows `shouldSatisfy` (not . null)
        map bvrAchievementRatio cashRows `shouldSatisfy` all (== Nothing)
        map bvrVarianceRatio cashRows `shouldSatisfy` all (== Nothing)
    it "存在しない予算・範囲外の版はNothing" do
        budgetVarianceView fixture (mkId 729999) Nothing False `shouldBe` Nothing
        budgetVarianceView fixture budget1 (Just 5) False `shouldBe` Nothing
        budgetVarianceView fixture budget1 (Just (-1)) False `shouldBe` Nothing
