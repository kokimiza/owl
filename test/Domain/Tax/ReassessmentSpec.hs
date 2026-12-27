{- | 今の属性・計算方式では結果の変わる、税務の判定と方式の評価（設計書 6.16.4・6.18.2、7 章 CHK-TAX-01・CHK-TXP-02）。

判定は、その時点の前提での計算の写しで、後から書き換えない。属性を訂正したら、判定し直すまで示すことを確かめる。
-}
module Domain.Tax.ReassessmentSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Word (Word64)
import Test.Hspec

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import Application.Command.Closing.ClosePeriod (closePeriod)
import Application.Command.Env
import Application.Command.Error (AppError (..))
import Application.Command.Run (commitCommands)
import Application.Port.Closing.ClosePeriod (ClosePeriodRequest (..))
import Domain.Book
import Domain.Book.Context (taxContext)
import Domain.Closing (ClosingError (..))
import Domain.LegalRule
    ( LegalRule (..)
    , LegalRuleCommand (..)
    , RuleId
    , RuleSet
    , constantRuleId
    , ruleSetRules
    )
import Domain.Shared.Check (CheckStatus (..), Finding (..), checkFindings)
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax
import Domain.Tax.Registration
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , ConsumptionTaxStatus (..)
    , Filing (..)
    , Jurisdiction (JP)
    , MethodSelection (..)
    , PeriodProfile (..)
    , TaxpayerCommand (..)
    , TaxpayerInput (..)
    , findTaxpayer
    , methodEligibility
    , methodHistory
    )
import Interface.Catalog.Language (Language (..))
import Interface.Presenter.Book.Listing.Closing (checkTable)
import Support.AppFixtures
import Support.Fixtures (mkId, reason, supplierInput)
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures (individualProfile)

import Domain.Master.Counterparty qualified as Counterparty
import Domain.Shared.Check qualified as Check


ran :: Word64 -> BookState -> NonEmpty BookCommand -> IO BookState
ran n state commands = committedState <$> expectCommitted (commitCommands (envOn n) state commands)


supplier :: Counterparty.CounterpartyId
supplier = mkId 950


-- | 規則・納税者・2027 年の属性・仕入先をそろえた帳簿。
prepared :: IO (BookState, RuleSet, PeriodProfile)
prepared = do
    created <- bookCreated
    rules <- bundledRules
    profile <- individualProfile 2027
    state <-
        ran 2 created $
            WriteLegalRules (AdoptRuleSet rules)
                :| [ WriteTaxpayer (RegisterTaxpayer (mkId 901) (TaxpayerInput "山田太郎" Nothing JP))
                   , WriteTaxpayer (RecordPeriodProfile profile)
                   , WriteCounterparty (Counterparty.RegisterCounterparty supplier supplierInput)
                   , WriteTax (CheckRegistration (registeredSince 952 (fromGregorian 2026 1 1)))
                   ]
    pure (state, rules, profile)


registeredSince :: Int -> Day -> RegistrationCheck
registeredSince n since =
    RegistrationCheck {
        checkId = mkId n
        , checkCounterparty = supplier
        , checkNumber = "T1234567890123"
        , checkFormatValid = True
        , checkStatus = RegistrationActive since Nothing
        , checkCheckedAt = envRecordedAt (envOn 1)
        , checkSource = "適格請求書発行事業者公表サイト"
        }


-- | 課税事業者だけに当てはまる規則。
taxableOnly :: RuleId
taxableOnly = constantRuleId "consumption-tax.filing.individual"


input :: RuleSet -> PeriodProfile -> RuleId -> TaxAssessmentInput
input rules profile rule =
    TaxAssessmentInput {
        taxSubject = RefCounterparty supplier
        , taxPeriod = profilePeriod profile
        , taxEvidence = []
        , taxCategory = Taxable
        , taxRate = Just (1 / 10)
        , taxableAmount = Just (Money JPY 100000)
        , taxAmount = Just (Money JPY 10000)
        , taxRule = rule
        , taxCounterparty = Just supplier
        , taxTransactionDay = Just (fromGregorian 2027 1 10)
        , taxSupplierTotal = Just (Money JPY 110000)
        , taxAmountIncludedTotal = Just (Money JPY 110000)
        , taxAnswers =
            Just (Map.fromList [(c, True) | r <- ruleSetRules rules, ruleId r == rule, c <- preconditions r])
        }


treated, credited :: Int -> RuleSet -> PeriodProfile -> BookCommand
treated n rules profile =
    WriteTax (AssessTax (mkId n) (input rules profile taxableOnly) (envRecordedAt (envOn 1)))
credited n rules profile =
    WriteTax
        (AssessInputCredit (mkId n) (input rules profile qualifiedInvoiceRule) (envRecordedAt (envOn 1)))


choosing :: PeriodProfile -> ConsumptionTaxMethod -> BookCommand
choosing profile method =
    WriteTaxpayer
        ( SelectConsumptionTaxMethod
            (profilePeriod profile)
            (MethodSelection method Map.empty Nothing Nothing)
        )


correcting :: PeriodProfile -> BookCommand
correcting profile = WriteTaxpayer (CorrectPeriodProfile profile (reason "属性の訂正"))


exempt :: PeriodProfile -> PeriodProfile
exempt profile = profile {profileConsumptionTax = ExemptBusiness}


listed :: Text -> BookState -> [(CheckStatus, [Finding])]
listed key state =
    [ (Check.checkStatus c, checkFindings c)
    | c <- checkBook emptyCheckInputs state
    , Check.checkId c == key
    ]


assessments, methods :: BookState -> [(CheckStatus, [Finding])]
assessments = listed "CHK-TAX-01"
methods = listed "CHK-TXP-02"


spec :: Spec
spec = do
    describe "CHK-TAX-01 FR-TAX-014 結果の変わる税務の判定" do
        it "does not apply without an assessment" do
            (state, _, _) <- prepared
            assessments state `shouldBe` [(NotApplicable, [])]
        it "passes while the profile and the method are those of the assessment" do
            (state, rules, profile) <- prepared
            done <-
                ran
                    3
                    state
                    (choosing profile GeneralTaxation :| [treated 960 rules profile, credited 961 rules profile])
            assessments done `shouldBe` [(Passed, [])]
        it
            "lists an assessment whose rule no longer covers the corrected profile, and keeps it as recorded"
            do
                (state, rules, profile) <- prepared
                before' <- ran 3 state (treated 960 rules profile :| [])
                corrected <- ran 4 before' (correcting (exempt profile) :| [])
                assessments corrected `shouldBe` [(Warning, [TaxAssessmentFinding (mkId 960)])]
                findTaxAssessment (mkId 960) (bookTax corrected)
                    `shouldBe` findTaxAssessment (mkId 960) (bookTax before')
        it "lists a credit left out for an exempt business once the profile is corrected to taxable" do
            (state, rules, profile) <- prepared
            done <-
                ran
                    3
                    state
                    (correcting (exempt profile) :| [credited 961 rules profile, choosing profile GeneralTaxation])
            fmap taxAssessmentDeduction (findTaxAssessment (mkId 961) (bookTax done))
                `shouldBe` Just DeductionNotApplicable
            corrected <- ran 4 done (correcting profile :| [])
            assessments corrected `shouldBe` [(Warning, [TaxAssessmentFinding (mkId 961)])]
        it "lists a credit once another method is chosen, and not the assessments a method does not change" do
            (state, rules, profile) <- prepared
            done <-
                ran
                    3
                    state
                    (choosing profile GeneralTaxation :| [treated 960 rules profile, credited 961 rules profile])
            changed <- ran 4 done (choosing profile SimplifiedTaxation :| [])
            assessments changed `shouldBe` [(Warning, [TaxAssessmentFinding (mkId 961)])]
        it "lists a transaction that the corrected tax period no longer contains" do
            (state, rules, profile) <- prepared
            done <- ran 3 state (choosing profile GeneralTaxation :| [credited 961 rules profile])
            next <- individualProfile 2028
            outdatedAssessments
                (taxContext done) {profileOf = const (Just next {profilePeriod = profilePeriod profile})}
                (bookTax done)
                `shouldBe` [mkId 961]
        it "leaves out a correction that changes no result" do
            (state, rules, profile) <- prepared
            done <-
                ran
                    3
                    state
                    ( choosing profile GeneralTaxation
                        :| [ treated 960 rules profile
                           , credited 961 rules profile
                           , correcting profile {profileFiling = WhiteReturn}
                           ]
                    )
            assessments done `shouldBe` [(Passed, [])]
        it "leaves out the replaced assessment after assessing again" do
            (state, rules, profile) <- prepared
            done <- ran 3 state (treated 960 rules profile :| [correcting (exempt profile)])
            again <-
                ran
                    4
                    done
                    ( WriteTax
                        ( ReassessTax
                            (mkId 962)
                            (mkId 960)
                            (input rules profile taxableOnly)
                            (envRecordedAt (envOn 1))
                            (reason "属性の訂正")
                        )
                        :| []
                    )
            assessments again `shouldBe` [(Passed, [])]
        it "keeps to the registration known when it was assessed" do
            (state, rules, profile) <- prepared
            done <-
                ran
                    3
                    state
                    ( choosing profile GeneralTaxation
                        :| [ credited 961 rules profile
                           , WriteTax (CheckRegistration (registeredSince 953 (fromGregorian 2028 1 1)))
                           ]
                    )
            assessments done `shouldBe` [(Passed, [])]
        it "asks a close to acknowledge it, and names the assessment in the list" do
            (state, rules, profile) <- prepared
            done <- ran 3 state (treated 960 rules profile :| [])
            corrected <- ran 4 done (correcting (exempt profile) :| [])
            map asked [done, corrected] `shouldBe` [[], ["CHK-TAX-01"]]
            T.concat (checkTable Japanese corrected (checkBook emptyCheckInputs corrected))
                `shouldSatisfy` T.isInfixOf "TAX-"
    describe "CHK-TXP-02 TP4 FR-TXP-004 評価の変わる計算方式" do
        it "does not apply without a method" do
            (state, _, _) <- prepared
            methods state `shouldBe` [(NotApplicable, [])]
        it
            "lists the tax period once its profile is corrected, keeps the evaluation, and passes when chosen again"
            do
                (state, _, profile) <- prepared
                chosen <- ran 3 state (choosing profile GeneralTaxation :| [])
                methods chosen `shouldBe` [(Passed, [])]
                corrected <- ran 4 chosen (correcting (exempt profile) :| [])
                methods corrected `shouldBe` [(Warning, [TaxPeriodFinding (profilePeriod profile)])]
                evaluations profile corrected `shouldBe` evaluations profile chosen
                again <- ran 5 corrected (choosing profile GeneralTaxation :| [])
                methods again `shouldBe` [(Passed, [])]
                length (evaluations profile again) `shouldBe` 2
        it "lists it once the base sales exceed the limit, and not at the limit" do
            (state, _, profile) <- prepared
            chosen <- ran 3 state (choosing profile SimplifiedTaxation :| [])
            let
                withSales yen' = profile {profileBaseTaxableSales = Just (Money JPY yen')}
            atLimit <- ran 4 chosen (correcting (withSales 50000000) :| [])
            methods atLimit `shouldBe` [(Passed, [])]
            above <- ran 5 atLimit (correcting (withSales 50000001) :| [])
            methods above `shouldBe` [(Warning, [TaxPeriodFinding (profilePeriod profile)])]
    where
        evaluations profile state =
            map
                methodEligibility
                (foldMap (methodHistory (profilePeriod profile)) (findTaxpayer (bookTaxpayer state)))
        asked :: BookState -> [Text]
        asked state = case closePeriod (envOn 91) state (ClosePeriodRequest "2027-01" [] emptyCheckInputs) of
            Left (Rejected [BookClosingError (Unacknowledged checks)]) ->
                filter (== "CHK-TAX-01") (map Check.checkId checks)
            _ -> ["not asked"]
