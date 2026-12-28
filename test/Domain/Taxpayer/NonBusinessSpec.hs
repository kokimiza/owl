{- | 事業をしていない個人（設計書 6.18.4、FR-TXP-006）。

事業者に課される規則で判定しないことと、判定しないことを「対象外」と示さないことを確かめる。別の義務があるかもしれない。
-}
module Domain.Taxpayer.NonBusinessSpec (spec) where

import Data.Foldable (for_)
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Clock (UTCTime (..), nominalDay)
import Test.Hspec

import Data.Map.Strict qualified as Map

import Domain.LegalRule hiding (applyEvent, decide)
import Domain.Preservation hiding (applyEvent, decide)
import Domain.Shared.Money (Currency (..), Money (..), RoundingMethod (..))
import Domain.Shared.Ref (EntityRef (..))
import Domain.Storage (Availability (..))
import Domain.Tax
    ( DeductionEligibility (..)
    , TaxAssessmentInput (..)
    , TaxCategory (..)
    , TaxContext (TaxContext)
    , emptyTaxState
    , qualifiedInvoiceRule
    )
import Domain.Taxpayer
import Support.Fixtures (expectRight, mkId, reason)
import Support.Rules (bundledRules)
import Support.TaxpayerFixtures

import Domain.Deadline qualified as Deadline
import Domain.Tax qualified as Tax


taxpayerContext :: RuleSet -> TaxpayerContext
taxpayerContext set =
    TaxpayerContext {
        fiscalYearExists = const True
        , adoptedRuleSet = \v -> if v == ruleSetVersion set then Just set else Nothing
        , evidenceExists = const True
        }


-- | 納税者を登録し、課税期間の属性を順に記録する。
recorded :: RuleSet -> [TaxpayerCommand] -> Either [TaxpayerError] TaxpayerState
recorded set commands =
    foldl'
        next
        (Right emptyTaxpayers)
        (RegisterTaxpayer (mkId 1) (TaxpayerInput "山田太郎" Nothing JP) : commands)
    where
        next acc c = acc >>= \s -> foldl' applyEvent s <$> decide (taxpayerContext set) c s


now :: UTCTime
now = UTCTime (fromGregorian 2026 6 1) 36000


bought :: Day
bought = fromGregorian 2026 5 10


-- | 事業者ならそのまま評価できる入力。違うのは保存区分だけ。
assessedAs :: RuleSet -> PeriodProfile -> PreservationProfile -> (ComplianceResult, [Finding])
assessedAs set profile classification = (result, findings)
    where
        (result, _, findings) =
            assessCompliance
                (Just set)
                ComplianceInput {
                    ciClassification = Just classification
                    , ciObligations = []
                    , ciRecords = []
                    , ciTaxProfile = Just profile
                    , ciDeclaration = Nothing
                    , ciLocations = [LocationFact (mkId 3) Verified now (Just now)]
                    , ciTransactionDay = bought
                    , ciNow = now
                    , ciFreshness = 30 * nominalDay
                    , ciScan = Nothing
                    , ciDocumentKind = Nothing
                    , ciUnsearchable = []
                    }


taxContext :: RuleSet -> PeriodProfile -> TaxContext
taxContext set profile =
    TaxContext
        (const True)
        (const True)
        (\p -> if p == profilePeriod profile then Just profile else Nothing)
        (\v -> if v == ruleSetVersion set then Just set else Nothing)
        (const True)
        (const (Just GeneralTaxation))
        (const Down)


purchase :: PeriodProfile -> TaxAssessmentInput
purchase profile =
    TaxAssessmentInput {
        taxSubject = RefFact (mkId 1)
        , taxPeriod = profilePeriod profile
        , taxEvidence = []
        , taxCategory = Taxable
        , taxRate = Just (1 / 10)
        , taxableAmount = Just (Money JPY 100000)
        , taxAmount = Just (Money JPY 10000)
        , taxRule = qualifiedInvoiceRule
        , taxCounterparty = Just (mkId 5)
        , taxTransactionDay = Just bought
        , taxSupplierTotal = Nothing
        , taxAmountIncludedTotal = Nothing
        , taxAnswers = Nothing
        }


spec :: Spec
spec = do
    set <- runIO bundledRules
    private <- runIO (privateProfile 2026)
    business <- runIO (individualProfile 2027)
    corporate <- runIO (corporateProfile "CP2027" (fromGregorian 2027 4 1) (fromGregorian 2028 3 31))

    describe "FR-TXP-006 課税期間ごとの属性" $ do
        it "records an individual not in business, and starting a business from a later tax period" $ do
            state <-
                expectRight "taxpayer" (recorded set [RecordPeriodProfile private, RecordPeriodProfile business])
            let
                typeOn day = profileTaxpayerType <$> (findTaxpayer state >>= findProfileOn day)
            typeOn (fromGregorian 2026 12 31) `shouldBe` Just NonBusinessIndividual
            typeOn (fromGregorian 2027 1 1) `shouldBe` Just IndividualBusiness
        it "still refuses to switch between an individual and a corporation" $
            for_ [[private, corporate], [corporate, private {profilePeriod = profilePeriod business}]] \profiles ->
                recorded set (map RecordPeriodProfile profiles)
                    `shouldSatisfy` either (any isTypeChange) (const False)
        it "refuses attributes that only a business has, and a business without them" $ do
            for_
                [ private {profileFiling = BlueReturn}
                , private {profileFiling = WhiteReturn}
                , private {profileConsumptionTax = TaxableBusiness}
                , private {profileConsumptionTax = ExemptBusiness}
                , private {profileInvoice = profileInvoice business}
                , business {profileFiling = NoBusinessFiling}
                , business {profileConsumptionTax = NotInBusiness}
                ]
                \p ->
                    recorded set [RecordPeriodProfile p]
                        `shouldBe` Left [InconsistentBusinessStatus (profilePeriod p)]

    describe "FR-TXP-006 AC-123 保存義務を対象外とせず、事業の規則では判定しないと示す" $ do
        it "does not judge any class of evidence, not even a reference" $
            for_ [ElectronicTransactionPreservation, ScannerPreservation, NonStatutoryReference] \classification ->
                assessedAs set private classification
                    `shouldBe` (NotJudged, [Undetermined ClassifiedRequirement OutsideBusinessRules])
        it "keeps judging the evidence of a business" $
            fst (assessedAs set business {profileRange = profileRange private} NonStatutoryReference)
                `shouldBe` NotApplicable
        it "never treats it as settled or ready for the paper to be thrown away" $ do
            isUnresolvedResult NotJudged `shouldBe` True
            assessPaperDisposal NotJudged `shouldBe` PaperDisposalNeedsReview
        it "calculates no retention period, and never says that it expired" $ do
            let
                result =
                    calculateRetention
                        set
                        ( retentionInputFor
                            private
                            (profileRange private)
                            (ObligationInput OtherDocuments (Just bought) (Just True) Nothing)
                        )
            result `shouldBe` RetentionResult [] [NoBusinessRetention]
            isExpired (retentionStatus (fromGregorian 2099 1 1) result) `shouldBe` False

    describe "FR-TXP-006 事業者の規則を当てはめない" $ do
        it "matches no rule unless the rule names an individual not in business" $ do
            appliesToTaxpayer [] (Just NonBusinessIndividual) `shouldBe` False
            appliesToTaxpayer [IndividualBusiness, Corporation] (Just NonBusinessIndividual) `shouldBe` False
            appliesToTaxpayer [NonBusinessIndividual] (Just NonBusinessIndividual) `shouldBe` True
            map (appliesToTaxpayer [] . Just) [IndividualBusiness, Corporation] `shouldBe` [True, True]
            [ ruleId rule
              | rule <- ruleSetRules set
              , Right _ <-
                    [ selectRule
                        set
                        (ruleId rule)
                        (Subject (Just NonBusinessIndividual) Nothing Nothing (Just NotInBusiness))
                        bought
                    ]
              ]
                `shouldBe` []
        it "leaves every consumption tax method unjudged, whatever the answers are" $
            for_ [minBound .. maxBound] \method ->
                assessMethod
                    set
                    private
                    (Map.fromList [(c, True) | r <- ruleSetRules set, c <- preconditions r])
                    method
                    `shouldBe` MethodNeedsReview [] [NotJudgedOutsideBusiness]
        it "does not say that a purchase tax credit is available or not applicable" $ do
            events <-
                expectRight
                    "assessment"
                    ( Tax.decide
                        (taxContext set private)
                        (Tax.AssessInputCredit (mkId 9) (purchase private) now)
                        emptyTaxState
                    )
            let
                state = foldl' Tax.applyEvent emptyTaxState events
            map Tax.taxAssessmentDeduction (Tax.findTaxAssessmentsOf (RefFact (mkId 1)) state)
                `shouldSatisfy` \case [DeductionNeedsReview _] -> True; _ -> False
        it "derives no business deadline, even from a rule for every taxpayer" $ do
            let
                everyone rule = rule {Deadline.ruleTaxpayers = [], Deadline.ruleConsumptionTax = Nothing}
                rules =
                    [everyone rule | Just rule <- map Deadline.deadlineRuleFromLegalRule (ruleSetRules set)]
                due = Deadline.deriveTaxDeadlines (fromGregorian 2026 1 1) (fromGregorian 2029 1 1) rules . pure
            due business `shouldNotBe` []
            due private `shouldBe` []

    describe "FR-TXP-006 後から属性を直したとき" $
        it "marks a method chosen for a business as outdated, until it is chosen again" $ do
            let
                chosen =
                    SelectConsumptionTaxMethod
                        (profilePeriod private)
                        (MethodSelection GeneralTaxation Map.empty Nothing Nothing)
                was = business {profilePeriod = profilePeriod private, profileRange = profileRange private}
                corrected = [RecordPeriodProfile was, chosen, CorrectPeriodProfile private (reason "事業をしていなかった")]
                outdated state = maybe [] (outdatedMethods (const (Just set))) (findTaxpayer state)
            before' <- expectRight "taxpayer" (recorded set corrected)
            outdated before' `shouldBe` [profilePeriod private]
            again <- expectRight "taxpayer" (recorded set (corrected <> [chosen]))
            outdated again `shouldBe` []
    where
        isTypeChange = \case TaxpayerTypeChanged _ -> True; _ -> False
