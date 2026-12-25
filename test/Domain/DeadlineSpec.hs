module Domain.DeadlineSpec (spec) where

import Data.Time.Calendar (Day)
import Test.Hspec

import Domain.Contract
import Domain.Deadline hiding (applyEvent, decide)
import Domain.LegalRule (TaxpayerType (..))
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.DateRange (mkDateRange)
import Domain.Taxpayer.Profile
import Support.Fixtures
import Support.TaxpayerFixtures (bundledVersion, periodId, rangeOf)

import Domain.Deadline qualified as Deadline


profile :: MonadFail m => TaxpayerType -> ConsumptionTaxStatus -> Day -> Day -> m PeriodProfile
profile taxpayerType consumption from to = do
    period <- periodId "TP2026"
    range <- rangeOf from to
    version <- bundledVersion
    pure
        PeriodProfile {
            profilePeriod = period
            , profileRange = range
            , profileTaxpayerType = taxpayerType
            , profileFiling = BlueReturn
            , profileConsumptionTax = consumption
            , profileInvoice = NotRegistered
            , profileFiscalYear = FiscalYearId "FY2026-04"
            , profileRules = version
            , profileBaseTaxableSales = Nothing
            , profileBaseSales = Nothing
            , profileFilingExtension = 0
            }


corpProfileFixture :: MonadFail m => m PeriodProfile
corpProfileFixture = profile Corporation TaxableBusiness (day 2026 4 1) (day 2027 3 31)


individualProfileFixture :: MonadFail m => m PeriodProfile
individualProfileFixture = profile IndividualBusiness ExemptBusiness (day 2026 1 1) (day 2026 12 31)


corpFilingRule :: DeadlineRule
corpFilingRule =
    DeadlineRule {
        ruleKey = "corporation-tax.filing"
        , ruleTitle = "法人税の確定申告"
        , ruleCategory = TaxFiling
        , ruleTaxpayers = [Corporation]
        , ruleConsumptionTax = Nothing
        , ruleOffset = MonthsAfterPeriodEnd 2
        , ruleUseFilingExtension = True
        , ruleDeferOnHoliday = True
        , ruleNote = Nothing
        , ruleBasis = Just "法人税法第74条第1項"
        , ruleVersionNumber = Just 1
        , ruleReview = Nothing
        }


consumptionRule :: DeadlineRule
consumptionRule =
    DeadlineRule {
        ruleKey = "consumption-tax.filing"
        , ruleTitle = "消費税の確定申告"
        , ruleCategory = TaxFiling
        , ruleTaxpayers = []
        , ruleConsumptionTax = Just TaxableBusiness
        , ruleOffset = MonthsAfterPeriodEnd 2
        , ruleUseFilingExtension = False
        , ruleDeferOnHoliday = True
        , ruleNote = Nothing
        , ruleBasis = Nothing
        , ruleVersionNumber = Nothing
        , ruleReview = Nothing
        }


rentContractFixture :: Maybe Contract
rentContractFixture =
    either
        (const Nothing)
        (\events -> findContract (mkId 1) (foldl' applyEvent emptyContracts events))
        ( decide
            (ContractContext (const True) (const True) (const (Just True)) (const Nothing) (const Nothing))
            (RegisterContract (mkId 1) input)
            emptyContracts
        )
    where
        input =
            ContractInput {
                contractTitle = "事務所の賃貸借"
                , contractKind = LeaseContract
                , contractCounterparty = Nothing
                , contractStartsOn = day 2026 4 1
                , contractEndsOn = Just (day 2028 3 31)
                , contractRenewal = AutoRenewal 24
                , contractNoticeDays = 90
                , contractPayment = Just (PaymentTerms (yen 120000) (BillingCycle 1) (day 2026 4 30))
                , contractNote = Nothing
                }


spec :: Spec
spec = do
    corpProfile <- runIO corpProfileFixture
    individualProfile <- runIO individualProfileFixture
    rentContract <- runIO (maybe (fail "rent contract fixture") pure rentContractFixture)
    describe "deriveTaxDeadlines（FR-DLN-001）" $ do
        it "法人: 事業年度末の2か月後の月末が期限になる" $ do
            let
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [corpFilingRule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
            map deadlineSource result
                `shouldBe` [FromTaxRule "corporation-tax.filing" (profilePeriod corpProfile)]
        it "個人事業者には法人の規則が当てはまらない" $
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [corpFilingRule] [individualProfile]
                `shouldBe` []
        it "免税事業者には消費税の規則が当てはまらない" $
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [consumptionRule] [individualProfile]
                `shouldBe` []
        it "課税事業者には消費税の規則が当てはまる" $ do
            let
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [consumptionRule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
        it "申告期限の延長月数が加わる" $ do
            let
                extended = corpProfile {profileFilingExtension = 1}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [corpFilingRule] [extended]
            map deadlineDueOn result `shouldBe` [day 2027 6 30]
        it "延長を使わない規則には延長が加わらない" $ do
            let
                extended = corpProfile {profileFilingExtension = 1}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [consumptionRule] [extended]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
        it "期間の外の期限は含めない（境界は含む）" $ do
            deriveTaxDeadlines (day 2027 6 1) (day 2027 12 31) [corpFilingRule] [corpProfile]
                `shouldBe` []
            map
                deadlineDueOn
                (deriveTaxDeadlines (day 2027 5 31) (day 2027 5 31) [corpFilingRule] [corpProfile])
                `shouldBe` [day 2027 5 31]
        it "DaysAfterPeriodEnd は期間末日からの日数で決まる" $ do
            let
                rule = corpFilingRule {ruleOffset = DaysAfterPeriodEnd 15, ruleUseFilingExtension = False}
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [rule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 4 15]
        it "MonthsAfterPeriodStart は期間途中の期限を表せる" $ do
            let
                rule =
                    corpFilingRule {
                        ruleOffset = MonthsAfterPeriodStart 8
                        , ruleUseFilingExtension = False
                        , ruleDeferOnHoliday = False
                        }
                result = deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [rule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2026 12 31]
        it "不正な規則（空の識別子・負のずらし）は導出に使わない" $ do
            let
                bad1 = corpFilingRule {ruleKey = ""}
                bad2 = corpFilingRule {ruleOffset = MonthsAfterPeriodEnd (-1)}
            validateRule bad1 `shouldNotBe` []
            validateRule bad2 `shouldNotBe` []
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [bad1, bad2] [corpProfile]
                `shouldBe` []
        it "空の題名の規則も導出に使わず、正当な規則は拒否しない（完全性）" $ do
            validateRule corpFilingRule `shouldBe` []
            validateRule corpFilingRule {ruleTitle = "  "} `shouldNotBe` []
            deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [corpFilingRule {ruleTitle = ""}] [corpProfile]
                `shouldBe` []
        it "複数の期限は期限日の順に並ぶ" $ do
            let
                early =
                    corpFilingRule {
                        ruleKey = "a.early"
                        , ruleOffset = MonthsAfterPeriodStart 2
                        , ruleUseFilingExtension = False
                        }
                result =
                    deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [corpFilingRule, early] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2026 6 30, day 2027 5 31]
    describe "deriveContractDeadlines（FR-DLN-002）" $ do
        it "申出期限と支払予定を導出する" $ do
            let
                result = deriveContractDeadlines (day 2027 12 1) (day 2028 1 31) [rentContract]
            map (\d -> (deadlineDueOn d, deadlineCategory d)) result
                `shouldBe` [ (day 2027 12 30, ContractPayment)
                           , (day 2028 1 1, ContractNotice)
                           , (day 2028 1 30, ContractPayment)
                           ]
            map deadlineAmount result `shouldBe` [Just (yen 120000), Nothing, Just (yen 120000)]
        it "解約済みの契約からは導出しない" $ do
            let
                terminated =
                    either
                        (const Nothing)
                        (\events -> findContract (mkId 1) (foldl' applyEvent state events))
                        ( decide
                            (ContractContext (const True) (const True) (const (Just True)) (const Nothing) (const Nothing))
                            (TerminateContract (mkId 1) (day 2027 6 1) why)
                            state
                        )
                state =
                    either
                        (const emptyContracts)
                        (foldl' applyEvent emptyContracts)
                        ( decide
                            (ContractContext (const True) (const True) (const (Just True)) (const Nothing) (const Nothing))
                            (RegisterContract (mkId 1) (contractContent rentContract))
                            emptyContracts
                        )
            fmap (deriveContractDeadlines (day 2027 7 1) (day 2028 12 31) . pure) terminated `shouldBe` Just []
    describe "FR-DLN-003 deriveDeadlines" $ do
        it "税務系と契約系を合わせて期限日の順に返す" $ do
            let
                result =
                    deriveDeadlines
                        (day 2027 5 1)
                        (day 2027 6 30)
                        [corpFilingRule]
                        [corpProfile]
                        [rentContract]
            map deadlineCategory result `shouldBe` [ContractPayment, TaxFiling, ContractPayment]
            map deadlineDueOn result `shouldBe` [day 2027 5 30, day 2027 5 31, day 2027 6 30]
    describe "6.34 銀行の営業日"
        $ it "年末年始・土日・祝日・振替休日は休み、祝日の一覧にない年の平日は分からない"
        $ [ (d, bankBusinessDay d)
          | d <-
                [ day 2026 12 30
                , day 2026 12 31
                , day 2027 1 1
                , day 2027 1 4
                , day 2027 3 20
                , day 2027 3 21
                , day 2027 3 22
                , day 2027 3 23
                , day 2028 1 3
                , day 2028 1 4
                , day 2028 1 8
                ]
          ]
            `shouldBe` [ (day 2026 12 30, Just True)
                       , (day 2026 12 31, Just False)
                       , (day 2027 1 1, Just False)
                       , (day 2027 1 4, Just True)
                       , (day 2027 3 20, Just False)
                       , (day 2027 3 21, Just False)
                       , (day 2027 3 22, Just False)
                       , (day 2027 3 23, Just True)
                       , (day 2028 1 3, Just False)
                       , (day 2028 1 4, Nothing)
                       , (day 2028 1 8, Just False)
                       ]
    describe "FR-DLN-004 休日による期限の繰り延べ（国税通則法第10条第2項）" $ do
        it "日曜日の期限は翌日に繰り延べる" $
            deferDeadline (day 2026 3 15) `shouldBe` (day 2026 3 16, False)
        it "土曜日の期限は日曜日を越えて月曜日に繰り延べる" $
            deferDeadline (day 2026 3 14) `shouldBe` (day 2026 3 16, False)
        it "平日の祝日の期限は翌日に繰り延べる" $
            deferDeadline (day 2026 2 11) `shouldBe` (day 2026 2 12, False)
        it "連休（憲法記念日・みどりの日・こどもの日・振替休日）を越える" $
            deferDeadline (day 2026 5 3) `shouldBe` (day 2026 5 7, False)
        it "国民の休日（敬老の日と秋分の日に挟まれた日）を越える" $
            deferDeadline (day 2026 9 21) `shouldBe` (day 2026 9 24, False)
        it "年末年始（12月29日〜1月3日）を越える" $
            deferDeadline (day 2026 12 29) `shouldBe` (day 2027 1 4, False)
        it "平日で祝日でなければ繰り延べない（完全性）" $
            deferDeadline (day 2027 3 15) `shouldBe` (day 2027 3 15, False)
        it "祝日データの範囲外の年は要確認として示す（推測で確定しない）" $ do
            deferDeadline (day 2028 3 15) `shouldBe` (day 2028 3 15, True)
            japaneseHoliday (day 2028 1 1) `shouldBe` Nothing
            japaneseHoliday (day 2026 1 1) `shouldBe` Just True
            japaneseHoliday (day 2026 1 5) `shouldBe` Just False
        it "税務系の期限には繰り延べが効き、元の日と根拠が残る" $ do
            let
                rule =
                    corpFilingRule {
                        ruleKey = "income-tax.filing"
                        , ruleTitle = "所得税の確定申告"
                        , ruleTaxpayers = [IndividualBusiness]
                        , ruleOffset = FixedDayAfterPeriodEnd 3 15
                        , ruleUseFilingExtension = False
                        , ruleBasis = Just "所得税法第120条第1項"
                        }
                result = deriveTaxDeadlines (day 2026 1 1) (day 2027 12 31) [rule] [individualProfile]
            map deadlineDueOn result `shouldBe` [day 2027 3 15]
            map deadlineOriginalDueOn result `shouldBe` [day 2027 3 15]
            map deadlineBasis result `shouldBe` [Just "所得税法第120条第1項"]
            map deadlineKey result
                `shouldBe` [TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)]
        it "繰り延べで期間に入る期限は含め、繰り延べで期間を出る期限は含めない" $ do
            let
                rule =
                    corpFilingRule {
                        ruleKey = "income-tax.filing"
                        , ruleTaxpayers = [IndividualBusiness]
                        , ruleOffset = FixedDayAfterPeriodEnd 3 15
                        , ruleUseFilingExtension = False
                        }
                profile2025 =
                    individualProfile {
                        profileRange =
                            maybe (profileRange individualProfile) id (mkDateRange (day 2025 1 1) (day 2025 12 31))
                        }
            -- 2026-03-15（日）→ 2026-03-16 に繰り延べる課税期間で確かめる
            deriveTaxDeadlines (day 2026 3 16) (day 2026 3 16) [rule] [profile2025]
                `shouldSatisfy` (not . null)
            deriveTaxDeadlines (day 2026 3 15) (day 2026 3 15) [rule] [profile2025]
                `shouldBe` []
        it "繰り延べを使わない規則では日曜日のまま" $ do
            let
                rule =
                    corpFilingRule {
                        ruleOffset = FixedDayAfterPeriodEnd 3 15
                        , ruleTaxpayers = [IndividualBusiness]
                        , ruleUseFilingExtension = False
                        , ruleDeferOnHoliday = False
                        }
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [rule] [individualProfile]
            map deadlineDueOn result `shouldBe` [day 2027 3 15]
        it "契約系の期限は繰り延べない（契約の定めによる）" $ do
            let
                result = deriveContractDeadlines (day 2028 1 1) (day 2028 1 31) [rentContract]
            map deadlineDueOn result `shouldBe` [day 2028 1 1, day 2028 1 30]
            map deadlineDeferralUncertain result `shouldBe` [False, False]
        it "FixedDayAfterPeriodEnd の日が月の日数を超えれば月末に寄せる" $ do
            let
                rule =
                    corpFilingRule {
                        ruleOffset = FixedDayAfterPeriodEnd 2 31
                        , ruleUseFilingExtension = False
                        , ruleDeferOnHoliday = False
                        }
                result = deriveTaxDeadlines (day 2027 1 1) (day 2027 12 31) [rule] [corpProfile]
            map deadlineDueOn result `shouldBe` [day 2027 5 31]
        it "不正な FixedDayAfterPeriodEnd（日が0・32、月数が負）は導出に使わない" $ do
            validateRule corpFilingRule {ruleOffset = FixedDayAfterPeriodEnd 3 0} `shouldNotBe` []
            validateRule corpFilingRule {ruleOffset = FixedDayAfterPeriodEnd 3 32} `shouldNotBe` []
            validateRule corpFilingRule {ruleOffset = FixedDayAfterPeriodEnd (-1) 15} `shouldNotBe` []
            validateRule corpFilingRule {ruleOffset = FixedDayAfterPeriodEnd 3 15} `shouldBe` []
    describe "FR-DLN-005 期限の完了記録" $ do
        it "完了を記録し、完了日とメモを保持する" $ do
            let
                key = TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)
                result =
                    Deadline.decide
                        derivable
                        (CompleteDeadline key (day 2027 3 10) (Just "e-Taxで提出"))
                        emptyDeadlineCompletions
            result `shouldBe` Right [DeadlineCompleted key (day 2027 3 10) (Just "e-Taxで提出")]
            let
                state =
                    either (const emptyDeadlineCompletions) (foldl' Deadline.applyEvent emptyDeadlineCompletions) result
            fmap completionOn (findCompletion key state) `shouldBe` Just (day 2027 3 10)
            fmap completionNote (findCompletion key state) `shouldBe` Just (Just "e-Taxで提出")
        it "二重の完了記録を拒否する" $ do
            let
                key = TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)
                state =
                    foldl'
                        Deadline.applyEvent
                        emptyDeadlineCompletions
                        [DeadlineCompleted key (day 2027 3 10) Nothing]
            Deadline.decide derivable (CompleteDeadline key (day 2027 3 11) Nothing) state
                `shouldRejectWith` DeadlineAlreadyCompleted key
        it "空のメモを拒否し、メモなしは受け付ける（境界・完全性）" $ do
            let
                key = TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)
            Deadline.decide
                derivable
                (CompleteDeadline key (day 2027 3 10) (Just "  "))
                emptyDeadlineCompletions
                `shouldRejectWith` BlankDeadlineNote
            shouldAccept
                (Deadline.decide derivable (CompleteDeadline key (day 2027 3 10) Nothing) emptyDeadlineCompletions)
        it "帳簿から導出できない期限の完了は記録しない（導出できる期限は拒否しない）" $ do
            let
                known = TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)
                unknown = TaxDeadlineKey "no-such-rule" (profilePeriod individualProfile)
                onlyKnown = DeadlineContext (== known)
            Deadline.decide
                onlyKnown
                (CompleteDeadline unknown (day 2027 3 10) Nothing)
                emptyDeadlineCompletions
                `shouldRejectWith` UnknownDeadline unknown
            shouldAccept
                (Deadline.decide onlyKnown (CompleteDeadline known (day 2027 3 10) Nothing) emptyDeadlineCompletions)
        it "完了の取消は、完了記録があれば導出できなくなった期限にもできる" $ do
            let
                key = ContractDeadlineKey (mkId 1) ContractPayment (day 2026 4 30)
                state =
                    foldl'
                        Deadline.applyEvent
                        emptyDeadlineCompletions
                        [DeadlineCompleted key (day 2026 4 28) Nothing]
            Deadline.decide (DeadlineContext (const False)) (ReopenDeadline key why) state
                `shouldBe` Right [DeadlineReopened key why]
        it "完了を取り消すと未完了に戻り、経緯はイベントに残る" $ do
            let
                key = ContractDeadlineKey (mkId 1) ContractPayment (day 2026 4 30)
                state =
                    foldl'
                        Deadline.applyEvent
                        emptyDeadlineCompletions
                        [DeadlineCompleted key (day 2026 4 28) Nothing]
                result = Deadline.decide derivable (ReopenDeadline key why) state
            result `shouldBe` Right [DeadlineReopened key why]
            let
                state' = either (const state) (foldl' Deadline.applyEvent state) result
            findCompletion key state' `shouldBe` Nothing
        it "完了していない期限の取消を拒否する" $ do
            let
                key = TaxDeadlineKey "income-tax.filing" (profilePeriod individualProfile)
            Deadline.decide derivable (ReopenDeadline key why) emptyDeadlineCompletions
                `shouldRejectWith` DeadlineNotCompleted key


-- | すべての期限を導出できるとみなす文脈（完了記録の規則だけを確かめるとき）。
derivable :: DeadlineContext
derivable = DeadlineContext (const True)
