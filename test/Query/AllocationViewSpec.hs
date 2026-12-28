{- | 費用配賦の説明（設計書 6.24.6、FR-MGT-006）。

配賦先は生の割当ではなく部門名で示し、規則名・版・適用期間・
配賦元科目と金額・基準の種類と単位と出典と測定時点・合計と
端数の配分先と合計一致・構成比を持つ。
-}
module Query.AllocationViewSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time.Calendar (Day, fromGregorian)
import Test.Hspec

import Domain.Book (BookState, applyEvent, bookLedger, bookManagement)
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Book.Context (managementContext)
import Domain.Event (DomainEvent (..))
import Domain.Ledger.JournalEntry
    ( JournalEvent (..)
    , Origin (..)
    , findEntry
    , lineTags
    , reverseEntry
    )
import Domain.Management
    ( AllocationPresentation (..)
    , AllocationResult (..)
    , AllocationRule
    , AllocationVersion (..)
    , BasisKind (..)
    , BasisValue (..)
    , ManagementError
    , calculateAllocation
    , draftAllocation
    , findAllocation
    )
import Domain.Management.Tags
    ( AllocationId
    , AppliedRate (..)
    , DepartmentId
    , LineTags (..)
    , LineTax (..)
    , PartyRegistration (..)
    , RateBasis (..)
    , TaxTreatment (..)
    , emptyLineTags
    )
import Domain.Shared.Occasion (Occasion (..))
import Query.AllocationView
import Support.Fixtures (assured, expectRight, mkId, reason)
import Support.ManagementFixtures


rent, sales, cash :: AccountId
rent = mkId 721001
sales = mkId 721002
cash = mkId 721003


deptA, deptB, deptC :: DepartmentId
deptA = mkId 721101
deptB = mkId 721102
deptC = mkId 721103


alloc1 :: AllocationId
alloc1 = mkId 721201


tagsA, tagsB, tagsC :: LineTags
tagsA = emptyLineTags {tagDepartment = Just deptA}
tagsB = emptyLineTags {tagDepartment = Just deptB}
tagsC = emptyLineTags {tagDepartment = Just deptC}


version :: BasisKind -> AllocationVersion
version basis =
    AllocationVersion {
        avName = "家賃配賦"
        , avEffectiveFrom = fromGregorian 2026 1 1
        , avSourceAccount = rent
        , avSourceTags = emptyLineTags
        , avTargets = tagsA :| [tagsB, tagsC]
        , avBasis = basis
        , avPresentation = SameLineAllocation
        }


fixture :: BasisKind -> BookState
fixture basis =
    stateOf $
        accountEvents 721001 "5113" "地代家賃" Expense False
            <> accountEvents 721002 "4001" "売上高" Income False
            <> accountEvents 721003 "1011" "現金" Asset False
            <> [ departmentEvent deptA "A" "営業部"
               , departmentEvent deptB "B" "製造部"
               , departmentEvent deptC "C" "管理部"
               , allocationEvent alloc1 (version basis)
               ]
            -- 2026-01 家賃 100,001（配賦元。端数が出る金額）
            <> postedEntryEvents
                721301
                (fromGregorian 2026 1 25)
                "家賃"
                [(rent, Debit, 100001, emptyLineTags), (cash, Credit, 100001, emptyLineTags)]
            -- 2026-01 部門別売上（売上高基準の材料）
            <> postedEntryEvents
                721302
                (fromGregorian 2026 1 20)
                "売上"
                [ (cash, Debit, 600000, emptyLineTags)
                , (sales, Credit, 300000, tagsA)
                , (sales, Credit, 200000, tagsB)
                , (sales, Credit, 100000, tagsC)
                ]


spec :: Spec
spec = describe "allocationView（費用配賦の説明）" do
    it "配賦先名・規則名と版・配賦元・基準の出典と測定時点・端数・合計一致を持つ" do
        let
            state = fixture AreaBasis
            rule = maybe (error "rule") id (findAllocation alloc1 (bookManagement state))
            basisValues =
                [ BasisValue tagsA 50 "面積表（2026年1月）" (fromGregorian 2026 1 5)
                , BasisValue tagsB 30 "面積表（2026年1月）" (fromGregorian 2026 1 5)
                , BasisValue tagsC 20 "面積表（2026年1月）" (fromGregorian 2026 1 5)
                ]
        result <-
            expectRight
                "result"
                (calculateAllocation rule (fromGregorian 2026 1 31) (period 2026 1) 100001 basisValues)
        let
            report = allocationReport state rule (version AreaBasis) result basisValues
        alrRuleName report `shouldBe` "家賃配賦"
        alrVersionFrom report `shouldBe` fromGregorian 2026 1 1
        alrPeriod report `shouldBe` period 2026 1
        alrSourceAccountName report `shouldBe` "地代家賃"
        alrSourceAmount report `shouldBe` 100001
        alrBasisUnit report `shouldBe` AreaUnit
        map alrTargetLabel (alrRows report) `shouldBe` ["営業部", "製造部", "管理部"]
        map alrBasisSource (alrRows report)
            `shouldBe` replicate 3 (Just "面積表（2026年1月）")
        map alrBasisMeasuredOn (alrRows report)
            `shouldBe` replicate 3 (Just (fromGregorian 2026 1 5))
        map alrShare (alrRows report)
            `shouldBe` [Just (50001 / 100001), Just (30000 / 100001), Just (20000 / 100001)]
        alrTotalAllocated report `shouldBe` Just 100001
        alrBalanced report `shouldBe` Just True
        -- 端数の1円は小数部の大きい営業部へ
        alrRemainderTargets report `shouldBe` ["営業部"]
    it "基準の単位は種類ごとに決まる" do
        basisUnitOf AreaBasis `shouldBe` AreaUnit
        basisUnitOf HeadcountBasis `shouldBe` HeadcountUnit
        basisUnitOf SalesBasis `shouldBe` YenUnit
        basisUnitOf WorkHoursBasis `shouldBe` HourUnit
        basisUnitOf (CustomBasis "機械時間") `shouldBe` CustomUnit "機械時間"
    it "売上高基準は帳簿の部門別売上から基準を導出し、出典を明示する" do
        let
            state = fixture SalesBasis
            rule = maybe (error "rule") id (findAllocation alloc1 (bookManagement state))
            report = allocationPreview state (period 2026 1) rule
        alrSourceAmount report `shouldBe` 100001
        map alrBasisValue (alrRows report) `shouldBe` [Just 300000, Just 200000, Just 100000]
        map alrBasisMeasuredOn (alrRows report)
            `shouldBe` replicate 3 (Just (fromGregorian 2026 1 31))
        alrWarnings report `shouldContain` [AllocationBasisDerivedWarning]
        alrBalanced report `shouldBe` Just True
    it "面積基準は基準値がなければ金額を作らず、不足を警告する" do
        let
            state = fixture AreaBasis
            rule = maybe (error "rule") id (findAllocation alloc1 (bookManagement state))
            report = allocationPreview state (period 2026 1) rule
        map alrAmount (alrRows report) `shouldBe` [Nothing, Nothing, Nothing]
        alrTotalAllocated report `shouldBe` Nothing
        alrWarnings report
            `shouldContain` [AllocationBasisMissingWarning ["営業部", "製造部", "管理部"]]
    it "記録済みの配賦仕訳があればその金額を示し、基準不明を明示する" do
        let
            state =
                stateOf $
                    accountEvents 721001 "5113" "地代家賃" Expense False
                        <> accountEvents 721003 "1011" "現金" Asset False
                        <> [ departmentEvent deptA "A" "営業部"
                           , departmentEvent deptB "B" "製造部"
                           , departmentEvent deptC "C" "管理部"
                           , allocationEvent alloc1 (version AreaBasis)
                           ]
                        <> entryEventsWithOrigin
                            721401
                            (fromGregorian 2026 1 31)
                            "費用配賦"
                            (FromAllocation alloc1 (period 2026 1))
                            True
                            [ (rent, Debit, 50001, tagsA)
                            , (rent, Debit, 30000, tagsB)
                            , (rent, Debit, 20000, tagsC)
                            , (rent, Credit, 100001, emptyLineTags)
                            ]
            rule = maybe (error "rule") id (findAllocation alloc1 (bookManagement state))
            report = allocationPreview state (period 2026 1) rule
        map alrAmount (alrRows report) `shouldBe` [Just 50001, Just 30000, Just 20000]
        alrSourceAmount report `shouldBe` 100001
        alrBalanced report `shouldBe` Just True
        alrWarnings report `shouldContain` [AllocationRecordedWarning]
        map alrBasisValue (alrRows report) `shouldBe` [Nothing, Nothing, Nothing]
    it "MG15 FR-MGT-006 取り消した配賦仕訳は、記録済みとして示さない" do
        let
            state = reversedOn (fromGregorian 2026 1 31) (bookedAllocation (fixture AreaBasis))
            report = allocationPreview state (period 2026 1) (ruleIn state)
        alrWarnings report `shouldNotContain` [AllocationRecordedWarning]
        alrSourceAmount report `shouldBe` 100001
    it "MG15 FR-MGT-006 配賦を翌月の日付で取り消しても、元の期間の配賦をやり直せる" do
        let
            state = reversedOn (fromGregorian 2026 2 10) (bookedAllocation (fixture AreaBasis))
        alrSourceAmount (allocationPreview state (period 2026 1) (ruleIn state)) `shouldBe` 100001
        (_, result) <- expectRight "allocation" (draftIn state)
        arSourceAmount result `shouldBe` 100001
    it "FR-MGT-006 税区分の付いた配賦元も、画面と下書きで同じ金額になる" do
        let
            taxed =
                emptyLineTags {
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
            state =
                foldl'
                    applyEvent
                    (fixture AreaBasis)
                    ( postedEntryEvents
                        721303
                        (fromGregorian 2026 1 26)
                        "駐車場代"
                        [(rent, Debit, 11000, taxed), (cash, Credit, 11000, emptyLineTags)]
                    )
        alrSourceAmount (allocationPreview state (period 2026 1) (ruleIn state)) `shouldBe` 111001
        (_, result) <- expectRight "allocation" (draftIn state)
        arSourceAmount result `shouldBe` 111001


ruleIn :: BookState -> AllocationRule
ruleIn = assured . findAllocation alloc1 . bookManagement


draftIn :: BookState -> Either [ManagementError] (JournalEvent, AllocationResult)
draftIn state =
    draftAllocation
        (managementContext Recording state)
        (mkId 721499)
        alloc1
        (period 2026 1)
        (fromGregorian 2026 1 31)
        [BasisValue target 1 "面積表" (fromGregorian 2026 1 5) | target <- [tagsA, tagsB, tagsC]]
        (bookManagement state)


-- | 2026-01 の配賦を確定した帳簿。
bookedAllocation :: BookState -> BookState
bookedAllocation state =
    foldl'
        applyEvent
        state
        ( entryEventsWithOrigin
            721401
            (fromGregorian 2026 1 31)
            "費用配賦"
            (FromAllocation alloc1 (period 2026 1))
            True
            [(rent, Debit, 100001, tagsA), (rent, Credit, 100001, emptyLineTags)]
        )


-- | その配賦を取り消した帳簿。
reversedOn :: Day -> BookState -> BookState
reversedOn day state =
    foldl'
        applyEvent
        state
        [JournalEvent (JournalDrafted reversal), JournalEvent (JournalPosted (mkId 721402) mempty)]
    where
        reversal =
            assured $
                findEntry (mkId 721401) (bookLedger state)
                    >>= either (const Nothing) Just . reverseEntry lineTags (mkId 721402) day (reason "基準の誤り")
