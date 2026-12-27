-- | 管理会計画面の組み立て：対象期間・科目・部門の選択と絞り込み。
module Query.ManagementViewSpec (spec) where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (addDays, fromGregorian)
import Test.Hspec

import Domain.Book
    ( BookState
    , applyEvent
    , bookLedger
    )
import Domain.Book.Account (AccountId, AccountType (..), Side (..))
import Domain.Event (DomainEvent (..))
import Domain.Ledger.Journal (JournalEvent (..), findEntry, lineTags, reverseEntry)
import Domain.Management
    ( AllocationPresentation (..)
    , AllocationVersion (..)
    , BasisKind (..)
    , BudgetCellKey (..)
    , BudgetEdition (..)
    , DayOfMonth (EndOfMonth)
    , ManagementEvent (BudgetEditionRecorded, RecurringRegistered)
    , RecurringInput (..)
    , Schedule (Monthly)
    , budgetId
    )
import Domain.Management.Tags
    ( AllocationId
    , BudgetId
    , DepartmentId
    , LineTags (..)
    , emptyLineTags
    )
import Domain.Master.Counterparty
    ( CounterpartyEvent (..)
    , CounterpartyId
    , CounterpartyInput (..)
    , CounterpartyRole (..)
    )
import Domain.Master.JournalTemplate (TemplateLine (..))
import Domain.Period.FiscalYear (FiscalYearId (..))
import Interface.Controller.Management.Budget (cycleSelection)
import Query.AllocationView (AllocationReport (..), AllocationRow (..))
import Query.BudgetVarianceView
    ( BudgetVarianceRow (..)
    , BudgetVarianceView (..)
    )
import Query.Forecast (SettlementSegment (..))
import Query.ManagementView
import Support.Fixtures
    ( expectJust
    , expectRight
    , mkId
    , pos
    , reason
    )
import Support.ManagementFixtures


sales, rent, cash :: AccountId
sales = mkId 722001
rent = mkId 722002
cash = mkId 722003


deptSales, deptAdmin :: DepartmentId
deptSales = mkId 722101
deptAdmin = mkId 722102


budget1 :: BudgetId
budget1 = mkId 722201


alloc1 :: AllocationId
alloc1 = mkId 722301


tagsSales, tagsAdmin :: LineTags
tagsSales = emptyLineTags {tagDepartment = Just deptSales}
tagsAdmin = emptyLineTags {tagDepartment = Just deptAdmin}


fixture :: BookState
fixture =
    stateOf $
        accountEvents 722001 "4001" "売上高" Income False
            <> accountEvents 722002 "5113" "地代家賃" Expense False
            <> accountEvents 722003 "1011" "現金" Asset False
            <> [ departmentEvent deptSales "S" "営業部"
               , departmentEvent deptAdmin "A" "管理部"
               , budgetEvent
                    budget1
                    "当初予算"
                    [ (BudgetCellKey sales (period 2026 1) tagsSales, 1000000)
                    , (BudgetCellKey rent (period 2026 1) tagsAdmin, 300000)
                    , (BudgetCellKey rent (period 2026 2) tagsAdmin, 300000)
                    ]
               , allocationEvent
                    alloc1
                    AllocationVersion {
                        avName = "家賃配賦"
                        , avEffectiveFrom = fromGregorian 2026 1 1
                        , avSourceAccount = rent
                        , avSourceTags = emptyLineTags
                        , avTargets = tagsSales :| [tagsAdmin]
                        , avBasis = SalesBasis
                        , avPresentation = SameLineAllocation
                        }
               ]
            <> postedEntryEvents
                722401
                (fromGregorian 2026 1 20)
                "売上"
                [ (cash, Debit, 1000000, emptyLineTags)
                , (sales, Credit, 600000, tagsSales)
                , (sales, Credit, 400000, tagsAdmin)
                ]
            <> postedEntryEvents
                722402
                (fromGregorian 2026 1 25)
                "家賃"
                [(rent, Debit, 300000, tagsAdmin), (cash, Credit, 300000, emptyLineTags)]


spec :: Spec
spec = do
    managementSpec
    forecastSpec


managementSpec :: Spec
managementSpec = describe "managementView（管理会計の組み立てと選択）" do
    it "選択肢に期間・科目・部門が名前付きで並ぶ" do
        let
            options = managementOptions (fromGregorian 2026 2 15) fixture
        moPeriods options `shouldContain` [period 2026 1, period 2026 2]
        map snd (moAccounts options) `shouldContain` ["4001 売上高", "5113 地代家賃"]
        map snd (moDepartments options) `shouldBe` ["営業部", "管理部"]
    it "予算を選んでいなければ、登録順ではなく会計年度が最も新しい予算を見る（版の選択と表が同じ予算を指す）" do
        let
            of' i year = ManagementEvent . BudgetEditionRecorded i (FiscalYearId year)
            edition label = BudgetEdition label (reason "年度計画") mempty
            older = mkId 722290
            state =
                stateOf
                    [ of' budget1 "FY2027" (edition "当初")
                    , of' budget1 "FY2027" (edition "修正")
                    , of' older "FY2026" (edition "当初")
                    ]
            seen selection = budgetId <$> selectedBudget selection state
        seen defaultSelection `shouldBe` Just budget1
        (bvvBudget <$> brView (budgetReport defaultSelection state)) `shouldBe` Just budget1
        seen defaultSelection {selBudget = Just older} `shouldBe` Just older
        -- 選んだものがなくなっていれば、最新に戻る
        seen defaultSelection {selBudget = Just (mkId 722299)} `shouldBe` Just budget1
        selectedBudget defaultSelection (stateOf []) `shouldBe` Nothing
    it "期間・科目・部門で予算予実を絞り込める" do
        let
            allRows = brRows (budgetReport defaultSelection fixture)
            byPeriod =
                brRows
                    ( budgetReport
                        defaultSelection {selPeriod = Just (period 2026 2)}
                        fixture
                    )
            byAccount =
                brRows
                    ( budgetReport
                        defaultSelection {selAccount = Just rent}
                        fixture
                    )
            byDepartment =
                brRows
                    ( budgetReport
                        defaultSelection {selDepartment = Just deptSales}
                        fixture
                    )
        length allRows `shouldSatisfy` (> length byPeriod)
        map (bcPeriod . bvrCell) byPeriod `shouldSatisfy` all (== period 2026 2)
        map (bcAccount . bvrCell) byAccount `shouldSatisfy` all (== rent)
        map bvrDepartmentId byDepartment `shouldSatisfy` all (== Just deptSales)
    it "予算予実は収益・費用だけを対象にし、現金などの資産・負債を混ぜない" do
        let
            report = budgetReport defaultSelection fixture
        map bvrAccountType (brRows report)
            `shouldSatisfy` all (`elem` [Just Income, Just Expense])
        map bvrAccountCode (brRows report) `shouldNotContain` ["1011"]
        -- 月次推移にも現金の増減を混ぜない（収益・費用の実績だけ）
        map (\(_, _, actual) -> actual) (brMonthly report)
            `shouldSatisfy` all (< 2000000)
    it "月次推移は絞り込み後の予算と実績を期間ごとに持つ" do
        let
            monthly =
                brMonthly
                    (budgetReport defaultSelection {selAccount = Just rent} fixture)
        monthly
            `shouldBe` [ (period 2026 1, 300000, 300000)
                       , (period 2026 2, 300000, 0)
                       ]
    it "配賦は選択期間で組み立て、部門で配賦先を絞れる" do
        let
            reports =
                allocationReports
                    (fromGregorian 2026 2 15)
                    defaultSelection {selPeriod = Just (period 2026 1)}
                    fixture
            filtered =
                allocationReports
                    (fromGregorian 2026 2 15)
                    defaultSelection {
                        selPeriod = Just (period 2026 1)
                        , selDepartment = Just deptSales
                        }
                    fixture
        map alrRuleName reports `shouldBe` ["家賃配賦"]
        map (map alrTargetLabel . alrRows) reports `shouldBe` [["営業部", "管理部"]]
        map (map alrTargetLabel . alrRows) filtered `shouldBe` [["営業部"]]
    it "選択の巡回は未選択を挟んで一巡する" do
        let
            options = [period 2026 1, period 2026 2]
        cycleSelection options Nothing 1 `shouldBe` Just (period 2026 1)
        cycleSelection options (Just (period 2026 1)) 1 `shouldBe` Just (period 2026 2)
        cycleSelection options (Just (period 2026 2)) 1 `shouldBe` Nothing
        cycleSelection options Nothing (-1) `shouldBe` Just (period 2026 2)
        cycleSelection ([] :: [Int]) Nothing 1 `shouldBe` Nothing
    it "予算がなければ予実は空で、版の情報もない" do
        let
            report = budgetReport defaultSelection (stateOf [])
        brView report `shouldBe` Nothing
        brRows report `shouldBe` []
        brMonthly report `shouldBe` []


-- 資金繰り予測の組み立て -------------------------------------------------------

receivable, payable :: AccountId
receivable = mkId 722501
payable = mkId 722502


customerA, customerB :: CounterpartyId
customerA = mkId 722601
customerB = mkId 722602


forecastAccounts :: [DomainEvent']
forecastAccounts =
    accountEvents 722001 "4001" "売上高" Income False
        <> accountEvents 722003 "1011" "現金" Asset False
        <> accountEvents 722501 "1021" "売掛金" Asset True
        <> accountEvents 722502 "2011" "買掛金" Liability True
        <> [ counterpartyEvent customerA "得意先A"
           , counterpartyEvent customerB "得意先B"
           , departmentEvent deptSales "S" "営業部"
           , departmentEvent deptAdmin "A" "管理部"
           ]


type DomainEvent' = Domain.Event.DomainEvent


-- | 決済済み24件（約20日で回収）と未消込の債権・債務、現金残高。
richForecastFixture :: BookState
richForecastFixture =
    stateOf $
        forecastAccounts
            <> concat
                [ postedEntryEventsDetailed
                    (722700 + i)
                    saleDay
                    "売上"
                    [ (receivable, Debit, 100000, tagsSales, Just customer, Just (addDays 30 saleDay))
                    , (sales, Credit, 100000, tagsSales, Just customer, Nothing)
                    ]
                    <> postedEntryEventsDetailed
                        (722800 + i)
                        settleDay
                        "回収"
                        [ (cash, Debit, 100000, emptyLineTags, Just customer, Nothing)
                        , (receivable, Credit, 100000, emptyLineTags, Just customer, Nothing)
                        ]
                    <> [ clearingEvent
                            (722900 + i)
                            receivable
                            settleDay
                            [(722700 + i, 1, 722800 + i, 1, 100000)]
                       ]
                | i <- [0 .. 23 :: Int]
                , let
                    saleDay = addDays (fromIntegral (i * 10)) (fromGregorian 2025 4 1)
                    settleDay = addDays (18 + fromIntegral (i `mod` 7)) saleDay
                    customer = if even i then customerA else customerB
                ]
            -- 未消込：営業部の債権 500,000（期日は基準日の2週間後）
            <> postedEntryEventsDetailed
                723001
                (fromGregorian 2026 1 20)
                "売上"
                [ (receivable, Debit, 500000, tagsSales, Just customerA, Just (fromGregorian 2026 2 28))
                , (sales, Credit, 500000, tagsSales, Just customerA, Nothing)
                ]
            -- 未消込：管理部の債権 200,000
            <> postedEntryEventsDetailed
                723002
                (fromGregorian 2026 1 22)
                "売上"
                [ (receivable, Debit, 200000, tagsAdmin, Just customerB, Just (fromGregorian 2026 3 10))
                , (sales, Credit, 200000, tagsAdmin, Just customerB, Nothing)
                ]
            -- 未消込：債務 150,000
            <> postedEntryEventsDetailed
                723003
                (fromGregorian 2026 1 25)
                "仕入"
                [ (rent, Debit, 150000, tagsAdmin, Just customerB, Nothing)
                , (payable, Credit, 150000, tagsAdmin, Just customerB, Just (fromGregorian 2026 2 25))
                ]
            <> accountEvents 722002 "5113" "地代家賃" Expense False


forecastSpec :: Spec
forecastSpec = describe "forecastReport（資金繰り予測の組み立て）" do
    it "空の帳簿では確率的予測を出さず、材料不足を警告する" do
        let
            report =
                forecastKept
                    (fromGregorian 2026 2 15)
                    defaultSelection
                    (stateOf [])
        frOrigin report `shouldBe` fromGregorian 2026 2 15
        frHorizonWeeks report `shouldBe` 12
        frProbabilistic report `shouldBe` False
        frBands report `shouldBe` []
        frWarnings report `shouldContain` [NoOpenItemsWarning]
        frWarnings report `shouldNotContain` [ScheduledFlowsExcludedWarning]
        map mrKind (frModels report)
            `shouldBe` [SurvivalModel, HierarchicalModel, BstsModel]
        map mrAdoptable (frModels report) `shouldBe` [Nothing, Nothing, Nothing]
    it "決済履歴があれば80%区間・中央値・実績・モデル検証を持つ" do
        let
            report =
                forecastKept
                    (fromGregorian 2026 2 15)
                    defaultSelection
                    richForecastFixture
        frProbabilistic report `shouldBe` True
        length (frBands report) `shouldBe` 12
        frBands report
            `shouldSatisfy` all
                (\band -> fbrLower band <= fbrMedian band && fbrMedian band <= fbrUpper band)
        frOpeningCash report `shouldBe` 2400000
        frReceivableTotal report `shouldBe` 700000
        frPayableTotal report `shouldBe` 150000
        frOpenItemCount report `shouldBe` 3
        frExpectedCollections report `shouldSatisfy` (> 0)
        frShortfallProbability report
            `shouldSatisfy` maybe False (\p -> p >= 0 && p <= 1)
        frActualCash report `shouldSatisfy` (not . null)
        frBaseline report `shouldSatisfy` ((== 12) . length)
        survival <- expectJust "the first model" (listToMaybe (frModels report))
        mrKind survival `shouldBe` SurvivalModel
        mrTrainingCount survival `shouldSatisfy` (>= 24)
        mrTrainingFrom survival `shouldSatisfy` maybe False (const True)
        -- 取引先効果は平均回収日数と遅延確率へ翻訳される
        frCounterpartyEffects report `shouldSatisfy` (not . null)
        frCounterpartyEffects report
            `shouldSatisfy` all
                ( \effect ->
                    ceExpectedDays effect > 0
                        && ceDelayProbability effect >= 0
                        && ceDelayProbability effect <= 1
                )
        map ceName (frCounterpartyEffects report)
            `shouldContain` ["得意先A"]
        -- 内部の量は詳細にだけある
        map fst (frDetail report) `shouldContain` [RunsDetail]
        frWarnings report `shouldNotContain` [ScheduledFlowsExcludedWarning]
    it "FR-HIS-012 基準日までに取り消した仕訳を、将来の入出金に数えない" do
        original <- expectJust "the sale" (findEntry (mkId 723001) (bookLedger richForecastFixture))
        let
            reversedOn day = do
                reversal <-
                    expectRight "reversal" (reverseEntry lineTags (mkId 723101) day (reason "二重登録") original)
                pure
                    ( forecastKept
                        (fromGregorian 2026 2 15)
                        defaultSelection
                        ( foldl'
                            applyEvent
                            richForecastFixture
                            [JournalEvent (JournalDrafted reversal), JournalEvent (JournalPosted (mkId 723101) mempty)]
                        )
                    )
        reversed <- reversedOn (fromGregorian 2026 2 10)
        (frOpenItemCount reversed, frReceivableTotal reversed) `shouldBe` (2, 200000)
        -- 基準日より後の取消は、基準日の時点ではまだ起きていない
        later <- reversedOn (fromGregorian 2026 2 20)
        (frOpenItemCount later, frReceivableTotal later) `shouldBe` (3, 700000)
    it "FR-MGT-007 現金の動きがなかった月も、月次の系列に 0 として並べる" do
        let
            received n day =
                postedEntryEventsDetailed
                    n
                    day
                    "入金"
                    [ (cash, Debit, 1000, emptyLineTags, Nothing, Nothing)
                    , (sales, Credit, 1000, emptyLineTags, Nothing, Nothing)
                    ]
            report =
                forecastKept
                    (fromGregorian 2026 5 15)
                    defaultSelection
                    ( stateOf
                        ( forecastAccounts
                            <> received 723201 (fromGregorian 2026 1 10)
                            <> received 723202 (fromGregorian 2026 3 10)
                            <> received 723203 (fromGregorian 2026 5 10)
                        )
                    )
        -- 基準日の月は途中なので、系列に入れない
        frBstsActual report
            `shouldBe` [(period 2026 1, 1000), (period 2026 2, 0), (period 2026 3, 1000), (period 2026 4, 0)]
        monthly <- expectJust "the monthly model" (find ((== BstsModel) . mrKind) (frModels report))
        (mrTrainingFrom monthly, mrTrainingTo monthly)
            `shouldBe` (Just (fromGregorian 2026 1 1), Just (fromGregorian 2026 4 30))
    it "部門で絞ると未消込の対象が変わる" do
        let
            report =
                forecastKept
                    (fromGregorian 2026 2 15)
                    defaultSelection {selDepartment = Just deptSales}
                    richForecastFixture
        frReceivableTotal report `shouldBe` 500000
        frPayableTotal report `shouldBe` 0
        frWarnings report `shouldContain` [ScheduledFlowsExcludedWarning]
    it "FR-MGT-003 FR-MGT-007 定期取引の回を、その週の入出金として基準の推計と予測の両方に入れる" do
        let
            today = fromGregorian 2026 2 15
            monthlyRent =
                ManagementEvent $
                    RecurringRegistered
                        (mkId 723301)
                        RecurringInput {
                            riDescription = "家賃"
                            , riTemplate =
                                Right
                                    ( TemplateLine rent Nothing Nothing Debit (Just (pos 90000))
                                        :| [TemplateLine cash Nothing Nothing Credit (Just (pos 90000))]
                                    )
                            , riSchedule = Monthly EndOfMonth
                            , riAmounts = []
                            , riStartsOn = fromGregorian 2026 1 1
                            , riEndsOn = Nothing
                            , riContract = Nothing
                            }
            report = forecastKept today defaultSelection
            without = report richForecastFixture
            with = report (applyEvent richForecastFixture monthlyRent)
            -- 2/28 は 2 週目、3/31 は 7 週目、4/30 は 11 週目の終わりまでに入る
            taken = [0, 90000, 90000, 90000, 90000, 90000, 180000, 180000, 180000, 180000, 270000, 270000]
            less amounts = zipWith (-) amounts taken
        map snd (frBaseline with) `shouldBe` less (map snd (frBaseline without))
        map fbrMedian (frBands with) `shouldBe` less (map fbrMedian (frBands without))
        frPlanned with `shouldBe` [PlannedRow "家賃" 3 (-270000)]
        frWarnings with `shouldContain` [PastPlannedWarning "家賃" 1]
        frOpenItemCount with `shouldBe` frOpenItemCount without
        -- 絞ったときは、一部だけを足さない
        let
            narrowed = forecastKept today defaultSelection {selDepartment = Just deptSales}
        frBaseline (narrowed (applyEvent richForecastFixture monthlyRent))
            `shouldBe` frBaseline (narrowed richForecastFixture)
    it "FR-MGT-007 6.24.7.2 得意先への支払いを、得意先が払う速さで推定しない" do
        let
            sparse events =
                [ (segment, count)
                | SparseSegmentWarning segment count <-
                    frWarnings
                        ( forecastKept
                            (fromGregorian 2026 2 15)
                            defaultSelection
                            (foldl' applyEvent richForecastFixture events)
                        )
                ]
            asOther =
                CounterpartyEvent
                    ( CounterpartyRegistered
                        (mkId 723401)
                        (CounterpartyInput "税務署" Nothing Nothing Nothing Nothing (Other :| []))
                    )
            owedTo account side =
                postedEntryEventsDetailed
                    723402
                    (fromGregorian 2026 2 1)
                    "その他"
                    [ (account, side, 1000, emptyLineTags, Just (mkId 723401), Nothing)
                    , (cash, if side == Debit then Credit else Debit, 1000, emptyLineTags, Nothing, Nothing)
                    ]
        -- 得意先としてだけ登録した相手への買掛金がある
        sparse [] `shouldBe` [(ToSuppliers, 0)]
        sparse (asOther : owedTo payable Credit) `shouldBe` [(ToSuppliers, 0), (ToOthers, 0)]
        sparse (asOther : owedTo receivable Debit) `shouldBe` [(ToSuppliers, 0), (FromOthers, 0)]
        -- これから立つ買掛金も、支払う側で推定する
        let
            purchase =
                ManagementEvent $
                    RecurringRegistered
                        (mkId 723403)
                        RecurringInput {
                            riDescription = "顧問料"
                            , riTemplate =
                                Right
                                    ( TemplateLine rent Nothing Nothing Debit (Just (pos 30000))
                                        :| [TemplateLine payable Nothing (Just (mkId 723401)) Credit (Just (pos 30000))]
                                    )
                            , riSchedule = Monthly EndOfMonth
                            , riAmounts = []
                            , riStartsOn = fromGregorian 2026 2 20
                            , riEndsOn = Nothing
                            , riContract = Nothing
                            }
        sparse [asOther, purchase] `shouldBe` [(ToSuppliers, 0), (ToOthers, 0)]
    it "FR-MGT-007 期間・下限の額・模擬の回数・乱数の種は、指定した条件で計算して結果に示す" do
        let
            reportWith setting =
                forecastKeptOn setting (fromGregorian 2026 2 15) defaultSelection richForecastFixture
            usual = reportWith defaultForecastSetting
            changed =
                reportWith
                    defaultForecastSetting {
                        settingWeeks = 5
                        , settingRuns = Just 321
                        , settingFloor = 1000000000
                        }
        length (frBands changed) `shouldBe` 5
        (frRuns changed, frHorizonWeeks changed, frFloor changed) `shouldBe` (321, 5, 1000000000)
        -- どの経路も下限に届かないので、必ず資金不足になる
        frShortfallProbability changed `shouldBe` Just 1
        frShortfallProbability usual `shouldSatisfy` maybe False (< 1)
        frBands (reportWith defaultForecastSetting {settingSeed = 7}) `shouldNotBe` frBands usual
        frBands (reportWith defaultForecastSetting) `shouldBe` frBands usual
    it "FR-MGT-007 掛けの定期取引は、まだない債権として予測に入り、いまの債権の数と額には入らない" do
        let
            today = fromGregorian 2026 2 15
            sale =
                ManagementEvent $
                    RecurringRegistered
                        (mkId 723302)
                        RecurringInput {
                            riDescription = "保守料"
                            , riTemplate =
                                Right
                                    ( TemplateLine receivable Nothing (Just customerA) Debit (Just (pos 50000))
                                        :| [TemplateLine sales Nothing Nothing Credit (Just (pos 50000))]
                                    )
                            , riSchedule = Monthly EndOfMonth
                            , riAmounts = []
                            , riStartsOn = fromGregorian 2026 2 20
                            , riEndsOn = Just (fromGregorian 2026 3 1)
                            , riContract = Nothing
                            }
            without = forecastKept today defaultSelection richForecastFixture
            with = forecastKept today defaultSelection (applyEvent richForecastFixture sale)
            rise report = map snd (frBaseline report)
        -- 2/28 に立ち、この取引先のこれまでの期日（30 日）に合わせて、3/30 の週に入る基準の推計
        zipWith (-) (rise with) (rise without) `shouldBe` replicate 6 0 <> replicate 6 50000
        frReceivableTotal with `shouldBe` frReceivableTotal without
        frPlanned with `shouldBe` [PlannedRow "保守料" 1 50000]
