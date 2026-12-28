-- | 届いた納税者・税務・規則の採用・申告・期限の記録（eyrie の設計書 8.4）。
module Domain.Book.Step.TaxSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.Book
import Domain.Book.Step
import Domain.Contract
    ( BillingCycle (..)
    , ContractInput (..)
    , ContractKind (..)
    , PaymentTerms (..)
    , RenewalTerms (..)
    )
import Domain.Deadline (DeadlineCategory (..), DeadlineCommand (..), DeadlineKey (..))
import Domain.Event
import Domain.LegalRule
    ( LegalRule (..)
    , LegalRuleCommand (..)
    , mkRuleSet
    , ruleSetRules
    , ruleSetVersion
    )
import Domain.Shared.Money (RoundingMethod (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax
    ( TaxCommand (..)
    , TaxEvent (..)
    , findTaxAssessmentsOf
    , taxAssessmentCalculation
    , taxAssessmentId
    )
import Domain.Tax.Assessment (TaxAssessmentInput (..), TaxCategory (..))
import Domain.Tax.Registration
import Domain.TaxReturn (FiledTax (..), FilingKind (..), TaxReturnCommand (..), TaxReturnInput (..))
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , Jurisdiction (..)
    , MethodSelection (..)
    , PeriodProfile (..)
    , TaxpayerCommand (..)
    , TaxpayerInput (..)
    )
import Support.AppFixtures (bookCreated)
import Support.Fixtures
import Support.Rules (bundledRules)
import Support.Stepping
import Support.TaxpayerFixtures (individualProfile)

import Domain.Contract qualified as Contract
import Domain.LegalRule qualified as LegalRule
import Domain.Master.Counterparty qualified as Counterparty
import Domain.Period.FiscalYear qualified as Period
import Domain.Policy qualified as Policy
import Domain.Shared.Money qualified as Money
import Domain.Tax qualified as Tax


spec :: Spec
spec = describe "step for the taxpayer and taxes" $ do
    created <- runIO bookCreated
    jp <- runIO bundledRules
    profile <- runIO (individualProfile 2027)
    following <- runIO (individualProfile 2028)
    let
        supplier = mkId 60
        lease = mkId 900
        period = profilePeriod profile
        empty' = nothingJudged {judgedBook = created}
        by = decided
        base =
            unwrap
                $ put empty' . (1,[],)
                $ decided
                    empty'
                    [ WriteLegalRules (AdoptRuleSet jp)
                    , WriteCounterparty (Counterparty.RegisterCounterparty supplier supplierInput)
                    , recordFact 50
                    , WritePeriod (Period.AddFiscalYear (day 2028 1 1) (day 2028 12 31))
                    , WriteTaxpayer (RegisterTaxpayer (mkId 90) (TaxpayerInput "山田" Nothing JP))
                    , WriteTaxpayer (RecordPeriodProfile profile)
                    , WriteContract (Contract.RegisterContract lease (rent 100000))
                    ]
        rent amount =
            ContractInput {
                contractTitle = "事務所"
                , contractKind = LeaseContract
                , contractCounterparty = Nothing
                , contractStartsOn = day 2027 1 1
                , contractEndsOn = Nothing
                , contractRenewal = NoRenewal
                , contractNoticeDays = 0
                , contractPayment = Just (PaymentTerms (yen amount) (BillingCycle 1) (day 2027 1 31))
                , contractNote = Nothing
                }
        beside x y = outcomeIn [1] base (by base x) (by base y)
        corrected amount = WriteTaxpayer (CorrectPeriodProfile profile {profileBaseTaxableSales = Just (yen amount)} why)
        choose method =
            WriteTaxpayer (SelectConsumptionTaxMethod period (MethodSelection method Map.empty Nothing Nothing))
        at n = UTCTime (day 2027 6 n) 0

    describe "法令の規則の採用" $ do
        let
            adopting set = put empty' (1, [], [LegalRuleEvent (LegalRule.RuleSetAdopted set)])
            altered = mkRuleSet (ruleSetVersion jp) (map (\r -> r {preconditions = []}) (ruleSetRules jp))
        it "takes the same set once, even from a writer who did not know the first" $ do
            let
                once = adopting jp
            once `shouldSatisfy` taken
            fmap judgedBook (put (unwrap once) (2, [], [LegalRuleEvent (LegalRule.RuleSetAdopted jp)]))
                `shouldBe` fmap judgedBook once
        it "asks when one edition has two contents" $ do
            different <- expectRight "another content" altered
            put (unwrap (adopting jp)) (2, [], [LegalRuleEvent (LegalRule.RuleSetAdopted different)])
                `shouldSatisfy` notAllowed

    describe "納税者の属性と計算方式" $ do
        it "asks when one period is corrected in two ways, and takes the same correction once" $ do
            beside [corrected 9000000] [corrected 7000000] `shouldBe` Right Chosen
            beside [corrected 9000000] [corrected 9000000] `shouldBe` Right Together
        it "asks when two methods are chosen for one period, and takes the same choice once" $ do
            beside [choose GeneralTaxation] [choose SimplifiedTaxation] `shouldBe` Right Chosen
            beside [choose GeneralTaxation] [choose GeneralTaxation] `shouldBe` Right Together
        it "takes a correction beside a choice, and beside another period" $ do
            beside [corrected 90000000] [choose SimplifiedTaxation] `shouldBe` Right Together
            beside [corrected 90000000] [WriteTaxpayer (RecordPeriodProfile following)]
                `shouldBe` Right Together
        it "refuses a choice computed from attributes its writer knew to be corrected" $ do
            let
                chosen = by base [choose SimplifiedTaxation]
                known = unwrap (put base (2, [1], by base [corrected 90000000]))
            put known (3, [1], chosen) `shouldSatisfy` taken
            put known (3, [1, 2], chosen) `shouldSatisfy` refusedOtherwise
        it "asks when the taxpayer is registered twice" $ do
            let
                register n = [WriteTaxpayer (RegisterTaxpayer (mkId n) (TaxpayerInput "山田" Nothing JP))]
            outcomeIn [] empty' (by empty' (register 91)) (by empty' (register 92)) `shouldBe` Right Chosen
        it "does not lengthen the history when the same method is chosen again" $ do
            let
                chosen = unwrap (put base (2, [1], by base [choose GeneralTaxation]))
                again = unwrap (put chosen (3, [1, 2], by chosen [choose GeneralTaxation]))
            judgedBook again `shouldBe` judgedBook chosen

    describe "税務の判定" $ do
        let
            opened = unwrap (put base (8, [1], by base [WriteTaxpayer (RecordPeriodProfile following)]))
            next x y = outcomeIn [1, 8] opened (by opened x) (by opened y)
            input =
                TaxAssessmentInput {
                    taxSubject = RefFact (mkId 50)
                    , taxPeriod = later
                    , taxEvidence = []
                    , taxCategory = Taxable
                    , taxRate = Just (1 / 10)
                    , taxableAmount = Just (yen 100001)
                    , taxAmount = Just (yen 10001)
                    , taxRule = Tax.transitionalRule
                    , taxCounterparty = Just supplier
                    , taxTransactionDay = Just (day 2028 5 1)
                    , taxSupplierTotal = Just (yen 110000)
                    , taxAmountIncludedTotal = Just (yen 110000)
                    , taxAnswers = Just (Map.fromList [(c, True) | r <- ruleSetRules jp, c <- preconditions r])
                    }
            rounded how from =
                AdoptPolicy
                    ( Policy.AdoptPolicyVersion
                        Policy.defaultPolicyId
                        Policy.defaultPolicyContent {Policy.policyRounding = how}
                        from
                        why
                    )
            credit n on = WriteTax (AssessInputCredit (mkId n) input (at on))
            checked n on status =
                WriteTax . CheckRegistration $
                    RegistrationCheck (mkId n) supplier "T1234567890123" True status (at on) "公表サイト"
            active = RegistrationActive (day 2023 10 1) Nothing
            latest judged =
                map
                    taxAssessmentId
                    (take 1 (findTaxAssessmentsOf (RefFact (mkId 50)) (bookTax (judgedBook judged))))
            later = profilePeriod following
            chooseLater method =
                WriteTaxpayer (SelectConsumptionTaxMethod later (MethodSelection method Map.empty Nothing Nothing))
            inactive = checked 73 1 RegistrationInactive
            -- 控除の額まで計算できる帳簿
            ready =
                unwrap
                    ( put
                        opened
                        ( 2
                        , [1, 8]
                        , by
                            opened
                            [ chooseLater GeneralTaxation
                            , inactive
                            , rounded Up (day 2027 4 1)
                            ]
                        )
                    )
            amounts events =
                [Money.rounded <$> taxAssessmentCalculation a | TaxEvent (TaxAssessed a) <- events]
        it "takes a judgement beside a change of what it was computed from" $ do
            let
                judged = by ready [credit 70 3]
            -- 10,001 円の 70% は 7,000.7 円
            amounts judged `shouldBe` [Just 7001]
            for_
                [ WriteTaxpayer
                    (CorrectPeriodProfile following {profileConsumptionTax = LegalRule.ExemptBusiness} why)
                , chooseLater SimplifiedTaxation
                , checked 71 2 active
                , rounded Down (day 2027 4 2)
                ]
                \change -> do
                    outcomeIn [1, 2, 8] ready judged (by ready [change]) `shouldBe` Right Together
                    -- 変更を知っていた人の判定なら、変わった前提で計算し直す
                    let
                        changed = unwrap (put ready (3, [1, 2, 8], by ready [change]))
                    put changed (4, [1, 2, 3, 8], judged) `shouldSatisfy` refusedOtherwise
        it "refuses an amount that no recorded premise gives" $
            put
                ready
                ( 3
                , [1, 2, 8]
                , by
                    opened
                    [chooseLater GeneralTaxation, inactive, credit 70 3]
                )
                `shouldSatisfy` (not . taken)
        it "keeps the latest by the time of judgement, not by arrival" $ do
            let
                x = (2, [1, 8], by opened [credit 70 3])
                y = (3, [1, 8], by opened [credit 71 5])
            for_ (ordersOf opened [[x, y], [y, x]]) \reached -> fmap latest reached `shouldBe` Right [mkId 71]
        it "takes two checks of one supplier in either order" $
            next [checked 71 2 active] [checked 72 4 RegistrationUnknown] `shouldBe` Right Together
        it "asks when one judgement is replaced twice" $ do
            let
                judged = unwrap (put opened (2, [1, 8], by opened [credit 70 3]))
                replace n = by judged [WriteTax (ReassessInputCredit (mkId n) (mkId 70) input (at 5) why)]
            outcomeIn [1, 2, 8] judged (replace 71) (replace 72) `shouldBe` Right Chosen
            outcomeIn [1, 2, 8] judged (replace 71) (replace 71) `shouldBe` Right Together
        it "refuses a judgement that no recorded premise gives" $ do
            let
                known = unwrap (put opened (2, [1, 8], by opened [checked 71 2 active]))
                events = by known [credit 70 3]
            put known (3, [1, 2, 8], events) `shouldSatisfy` taken
            put opened (9, [1, 8], events) `shouldSatisfy` refusedOtherwise

    describe "申告" $ do
        let
            filed tax amends =
                TaxReturnInput {
                    returnKind = maybe InitialReturn (const AmendedReturn) amends
                    , returnTax = tax
                    , returnPeriod = period
                    , returnFiledOn = day 2028 3 1
                    , returnReport = Nothing
                    , returnAmends = amends
                    , returnReason = "計算の誤り" <$ amends
                    , returnDifferences = []
                    }
            record n tax amends = WriteTaxReturn (RecordTaxReturn (mkId n) (filed tax amends))
            known = unwrap (put base (2, [1], by base [record 95 IncomeTax Nothing]))
            next x y = outcomeIn [1, 2] known (by known [x]) (by known [y])
        it "asks when one return is filed twice, and takes other kinds together" $ do
            beside [record 95 IncomeTax Nothing] [record 96 IncomeTax Nothing] `shouldBe` Right Chosen
            beside [record 95 IncomeTax Nothing] [record 95 IncomeTax Nothing] `shouldBe` Right Together
            beside [record 95 IncomeTax Nothing] [record 96 ConsumptionTax Nothing] `shouldBe` Right Together
        it "asks when one return is amended twice" $
            next (record 96 IncomeTax (Just (mkId 95))) (record 97 IncomeTax (Just (mkId 95)))
                `shouldBe` Right Chosen
        it "asks when one return is amended and withdrawn, and takes the same withdrawal once" $ do
            let
                withdrawn = WriteTaxReturn (WithdrawTaxReturn (mkId 95) why)
            next (record 96 IncomeTax (Just (mkId 95))) withdrawn `shouldBe` Right Chosen
            next withdrawn withdrawn `shouldBe` Right Together

    describe "期限の完了" $ do
        let
            taxKey = TaxDeadlineKey "income-tax.filing" period
            rentKey = ContractDeadlineKey lease ContractPayment (day 2027 3 31)
            complete key note = WriteDeadline (CompleteDeadline key (day 2027 3 30) note)
        it "asks when one deadline is completed in two ways, and takes the same completion once" $ do
            beside [complete taxKey Nothing] [complete taxKey (Just "郵送")] `shouldBe` Right Chosen
            beside [complete taxKey Nothing] [complete taxKey Nothing] `shouldBe` Right Together
            beside [complete taxKey Nothing] [complete rentKey Nothing] `shouldBe` Right Together
        it "takes a completion beside a change that removes the deadline" $ do
            beside
                [complete rentKey Nothing]
                [WriteContract (Contract.ChangeContract lease (rent 100000) {contractPayment = Nothing} why)]
                `shouldBe` Right Together
            beside
                [complete rentKey Nothing]
                [WriteContract (Contract.TerminateContract lease (day 2027 2 1) why)]
                `shouldBe` Right Together
        it "refuses a deadline that a writer who knew the contract could not see" $ do
            let
                events = by base [complete rentKey Nothing]
                ended = by base [WriteContract (Contract.TerminateContract lease (day 2027 2 1) why)]
                known = unwrap (put base (2, [1], ended))
            put known (3, [1, 2], events) `shouldSatisfy` notAllowed
            put known (3, [1], events) `shouldSatisfy` taken
