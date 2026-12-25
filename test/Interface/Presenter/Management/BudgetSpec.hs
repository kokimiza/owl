{- | 管理会計画面のプレゼンター：対象・期間・単位・定義の明示と、
桁区切り・好ましい/好ましくない差異・構成比の対象名と%・
予測の区間水準と内部表記の分離を検証する。
-}
module Interface.Presenter.Management.BudgetSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (fromGregorian)
import Test.Hspec

import Data.Text qualified as T

import Domain.Book (BookState)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Management
    ( AllocationPresentation (..)
    , AllocationVersion (..)
    , BasisKind (..)
    , BudgetCellKey (..)
    )
import Domain.Management.Tags
    ( AllocationId
    , BudgetId
    , DepartmentId
    , LineTags (..)
    , emptyLineTags
    )
import Interface.Catalog.Language (Language (..))
import Interface.Controller.Management.Budget (ManagementTab (..))
import Interface.Presenter.Management.Budget
    ( ManagementScreen (..)
    , percentText
    , presentManagement
    , signedPercentText
    )
import Interface.Presenter.Management.Budget.ForecastNote (forecastNotes)
import Query.Forecast (DueBasis (..), EstimateScope (..), SettlementSegment (..))
import Query.ManagementView
import Support.Fixtures (mkId)
import Support.ManagementFixtures


sales, rent, cash, receivable :: AccountId
sales = mkId 723001
rent = mkId 723002
cash = mkId 723003
receivable = mkId 723004


deptSales, deptAdmin :: DepartmentId
deptSales = mkId 723101
deptAdmin = mkId 723102


budget1 :: BudgetId
budget1 = mkId 723201


alloc1 :: AllocationId
alloc1 = mkId 723301


tagsSales, tagsAdmin :: LineTags
tagsSales = emptyLineTags {tagDepartment = Just deptSales}
tagsAdmin = emptyLineTags {tagDepartment = Just deptAdmin}


fixture :: BookState
fixture =
    stateOf $
        accountEvents 723001 "4001" "売上高" Income False
            <> accountEvents 723002 "5113" "地代家賃" Expense False
            <> accountEvents 723003 "1011" "現金" Asset False
            <> accountEvents 723004 "1021" "売掛金" Asset True
            <> [ departmentEvent deptSales "S" "営業部"
               , departmentEvent deptAdmin "A" "管理部"
               , budgetEvent
                    budget1
                    "当初予算"
                    [ (BudgetCellKey sales (period 2026 1) tagsSales, 1000000)
                    , (BudgetCellKey rent (period 2026 1) tagsAdmin, 300000)
                    ]
               , allocationEvent
                    alloc1
                    AllocationVersion {
                        avName = "家賃配賦"
                        , avEffectiveFrom = fromGregorian 2026 1 1
                        , avSourceAccount = rent
                        , avSourceTags = tagsAdmin
                        , avTargets = tagsSales :| [tagsAdmin]
                        , avBasis = SalesBasis
                        , avPresentation = SameLineAllocation
                        }
               ]
            <> postedEntryEvents
                723401
                (fromGregorian 2026 1 20)
                "売上"
                [ (receivable, Debit, 1200000, emptyLineTags)
                , (sales, Credit, 900000, tagsSales)
                , (sales, Credit, 300000, tagsAdmin)
                ]
            <> postedEntryEvents
                723402
                (fromGregorian 2026 1 25)
                "家賃"
                [(rent, Debit, 330000, tagsAdmin), (cash, Credit, 330000, emptyLineTags)]


screenOf :: ManagementTab -> ManagementScreen
screenOf tab =
    presentManagement
        Japanese
        (fromGregorian 2026 2 15)
        tab
        defaultSelection {selPeriod = Just (period 2026 1)}
        (const (Just fixture))
        fixture


allText :: ManagementScreen -> T.Text
allText screen =
    T.unlines $
        msContext screen
            <> msHeader screen
            <> concat (msRows screen)
            <> concat (msDetails screen)
            <> msNotes screen
            <> [label <> value | (label, _, value) <- msMeters screen]
            <> [legend | (_, segments) <- msStacked screen, (legend, _) <- segments]


spec :: Spec
spec = describe "presentManagement（管理会計画面）" do
    it "比率は小数1桁の%で、差異率は符号付き" do
        percentText (6 / 5) `shouldBe` "120.0%"
        percentText 0 `shouldBe` "0.0%"
        signedPercentText (1 / 5) `shouldBe` "+20.0%"
        signedPercentText (-1 / 10) `shouldBe` "-10.0%"
    it "予算予実は対象・版・単位・定義・桁区切り・好悪を示す" do
        let
            screen = screenOf BudgetTab'
            text = allText screen
        text `shouldSatisfy` T.isInfixOf "対象期間：2026年1月"
        text `shouldSatisfy` T.isInfixOf "版：当初予算（1/1）"
        text `shouldSatisfy` T.isInfixOf "単位：円"
        text `shouldSatisfy` T.isInfixOf "差異＝実績−予算"
        text `shouldSatisfy` T.isInfixOf "1,000,000"
        text `shouldSatisfy` T.isInfixOf "好ましくない差異"
        text `shouldSatisfy` T.isInfixOf "残予算"
        text `shouldSatisfy` T.isInfixOf "着地見込み"
        text `shouldSatisfy` T.isInfixOf "前年同月"
        -- 区分別集計があり、全体の単純合計達成率はない
        text `shouldSatisfy` T.isInfixOf "収益：予算"
        text `shouldSatisfy` T.isInfixOf "費用：予算"
        msMeters screen `shouldSatisfy` (not . null)
        msSpark screen `shouldSatisfy` maybe False (const True)
    it "配賦は配賦先名・規則名と版・基準の単位と出典・構成比の名前と%を示す" do
        let
            screen = screenOf AllocationTab'
            text = allText screen
        text `shouldSatisfy` T.isInfixOf "家賃配賦"
        text `shouldSatisfy` T.isInfixOf "営業部"
        text `shouldSatisfy` T.isInfixOf "管理部"
        text `shouldSatisfy` T.isInfixOf "基準：売上高（単位：円）"
        text `shouldSatisfy` T.isInfixOf "出典：帳簿の当月売上実績から導出"
        text `shouldSatisfy` T.isInfixOf "合計一致"
        text `shouldSatisfy` T.isInfixOf "%（"
        -- 生の割当（LineTags）は出ない
        text `shouldSatisfy` (not . T.isInfixOf "LineTags")
        text `shouldSatisfy` (not . T.isInfixOf "tagDepartment")
        msStacked screen `shouldSatisfy` (not . null)
    it "予測は対象・基準日・単位・80%区間の説明を示し、内部表記を主表示に出さない" do
        let
            screen = screenOf ForecastTab'
            text = allText screen
        text `shouldSatisfy` T.isInfixOf "対象：現金残高"
        text `shouldSatisfy` T.isInfixOf "予測基準日：2026-01-31"
        text `shouldSatisfy` T.isInfixOf "80%区間"
        text `shouldSatisfy` T.isInfixOf "単位：円"
        text `shouldSatisfy` (not . T.isInfixOf "x1000")
        -- 含めなかった予定がなければ、含めていないとは言わない
        text `shouldSatisfy` (not . T.isInfixOf "含めていません")
        -- sigma/draws は詳細の見出しの下にだけ出る
        let
            notes = msNotes screen
            detailIndex =
                [ i
                | (i, note) <- zip [0 :: Int ..] notes
                , "詳細（内部の量）" `T.isInfixOf` note
                ]
            internalBeforeDetail =
                [ note
                | (i, note) <- zip [0 :: Int ..] notes
                , maybe True (i <) (case detailIndex of d : _ -> Just d; [] -> Nothing)
                , "σ" `T.isInfixOf` note || "draws" `T.isInfixOf` note
                ]
        internalBeforeDetail `shouldBe` []
    it "FR-MGT-007 予測に加えた予定の件数と合計、加えなかった予定の名前と理由を示す" do
        let
            report =
                (forecastKept (fromGregorian 2026 1 31) defaultSelection (stateOf [])) {
                    frPlanned = [PlannedRow "家賃" 3 (-270000)]
                    , frEstimates =
                        [ EstimateRow (Just "甲商事") FromCustomers OwnHistory 31 True 2 450000
                        , EstimateRow Nothing ToSuppliers WholeHistory 52 False 1 (-8000)
                        ]
                    , frAssumedDues = [(DueByCounterparty, 6, 1100), (DueBySegment, 7, 1200), (DueByDefault, 8, 1300)]
                    , frWarnings =
                        [ PastPlannedWarning "駐車場" 2
                        , AmountUndecidedWarning "電気代" 4
                        , UnlinkedPaymentWarning "複合機"
                        , ScheduleUnavailableWarning "運転資金"
                        , OtherCurrencyWarning "外貨の貸付"
                        ]
                    }
            notes lang = forecastNotes lang report 0 0
            lineWith word = filter (T.isInfixOf word)
        lineWith "決済 " (notes Japanese)
            `shouldBe` [ "  甲商事（得意先からの回収）：2 件、合計 450,000 円。その取引先の記録（決済 31 件）から推定"
                       , "  取引先の記録なし（仕入先への支払い）：1 件、合計 -8,000 円。すべての記録（決済 52 件）から推定"
                       ]
        length (lineWith "延滞と分割払い" (notes Japanese)) `shouldBe` 1
        for_ [("6 件（1,100 円）", "同じ取引先の"), ("7 件（1,200 円）", "同じ区分の"), ("8 件（1,300 円）", "28 日後")] \(amount, basis) ->
            filter (T.isInfixOf basis) (lineWith amount (notes Japanese)) `shouldSatisfy` ((== 1) . length)
        lineWith "家賃" (notes Japanese) `shouldBe` ["  家賃：3 件、合計 -270,000 円"]
        for_ [Japanese, English] \lang ->
            [ (word, length (lineWith word (notes lang)))
            | word <- ["家賃", "駐車場", "電気代", "複合機", "運転資金", "外貨の貸付"]
            ]
                `shouldBe` [(word, 1) | word <- ["家賃", "駐車場", "電気代", "複合機", "運転資金", "外貨の貸付"]]
        [ w
          | w <- ["2", "4"]
          , not (any (T.isInfixOf w) (lineWith "駐車場" (notes Japanese) <> lineWith "電気代" (notes Japanese)))
          ]
            `shouldBe` []
