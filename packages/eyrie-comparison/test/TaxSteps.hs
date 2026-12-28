-- | 納税者・税務の判定・申告・規則の採用の、並べ方を変えて試す記録（FR-EYR-118）。契約と同じ帳簿で試す。
module TaxSteps
    ( TaxMaterial
    , mainPeriod
    , taxMaterialOf
    , taxRecords
    , taxCommands
    , hasTaxAssessment
    , hasProfileChange
    )
where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Domain.Book
import Domain.Event (DomainEvent (..))
import Domain.LegalRule
    ( LegalRuleCommand (..)
    , RuleSet
    , TaxpayerType (..)
    , mkRuleSet
    , mkRuleSetVersion
    , preconditions
    , ruleSetRules
    , ruleSetVersion
    )
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.DateRange (mkDateRange)
import Domain.Shared.Money (Currency (..), Money (..), RoundingMethod (..))
import Domain.Shared.Reason (mkReason)
import Domain.Shared.Ref (EntityRef (..))
import Domain.Tax (TaxCommand (..), TaxEvent (..), allTaxAssessments, taxAssessmentId)
import Domain.Tax.Assessment (TaxAssessmentInput (..), TaxCategory (..))
import Domain.Tax.Registration
import Domain.TaxReturn (FiledTax (..), FilingKind (..), TaxReturnCommand (..), TaxReturnInput (..))
import Domain.Taxpayer
    ( ConsumptionTaxMethod (..)
    , ConsumptionTaxStatus (..)
    , Filing (..)
    , InvoiceRegistration (..)
    , Jurisdiction (..)
    , MethodSelection (..)
    , PeriodProfile (..)
    , TaxPeriodId
    , TaxpayerCommand (..)
    , TaxpayerEvent (..)
    , TaxpayerInput (..)
    , mkTaxPeriodId
    )
import Eyrie (CommitId)
import Test.QuickCheck hiding (Positive)

import Data.Map.Strict qualified as Map
import Domain.Policy qualified as Policy
import Domain.Tax qualified as Tax

import Steps


-- | 使う値。組み立てに失敗しうるので、帳簿と一緒に一度だけ作る。
data TaxMaterial = TaxMaterial {
    rules :: RuleSet
    , nextRules :: RuleSet
    , profile :: PeriodProfile
    , otherProfile :: PeriodProfile
    }


mainPeriod :: TaxMaterial -> TaxPeriodId
mainPeriod = profilePeriod . profile


taxMaterialOf :: RuleSet -> Either String TaxMaterial
taxMaterialOf set = do
    version <- maybe (Left "version") Right (mkRuleSetVersion "test-1")
    next <- first show (mkRuleSet version (ruleSetRules set))
    whole <- range (fromGregorian 2027 1 1) (fromGregorian 2027 12 31)
    short <- range (fromGregorian 2026 11 1) (fromGregorian 2026 12 31)
    main' <- maybe (Left "period") Right (mkTaxPeriodId "TP2027")
    before <- maybe (Left "period") Right (mkTaxPeriodId "TP2026")
    let
        given =
            PeriodProfile {
                profilePeriod = main'
                , profileRange = whole
                , profileTaxpayerType = IndividualBusiness
                , profileFiling = BlueReturn
                , profileConsumptionTax = TaxableBusiness
                , profileInvoice = NotRegistered
                , profileFiscalYear = FiscalYearId "FY2027"
                , profileRules = ruleSetVersion set
                , profileBaseTaxableSales = Just (Money JPY 8000000)
                , profileBaseSales = Just (Money JPY 8000000)
                , profileFilingExtension = 0
                }
    pure
        TaxMaterial {
            rules = set
            , nextRules = next
            , profile = given
            , otherProfile =
                given {profilePeriod = before, profileRange = short, profileFiscalYear = FiscalYearId "FY2026-11"}
            }
    where
        range a b = maybe (Left "range") Right (mkDateRange a b)


-- | 一つの課税期間と、その判定・申告。
taxRecords :: TaxMaterial -> [BookCommand]
taxRecords made =
    [ WriteTaxpayer (RegisterTaxpayer (i' 90) (TaxpayerInput "山田" Nothing JP))
    , WriteTaxpayer (RecordPeriodProfile (profile made))
    , WriteTax (AssessInputCredit (i' 91) (creditOf made) (at 1))
    , WriteTaxReturn (RecordTaxReturn (i' 92) (filing (mainPeriod made) IncomeTax))
    ]


at :: Int -> UTCTime
at n = UTCTime (fromGregorian 2027 1 n) 0


creditOf :: TaxMaterial -> TaxAssessmentInput
creditOf made =
    TaxAssessmentInput {
        taxSubject = RefFact (i' 40)
        , taxPeriod = profilePeriod (profile made)
        , taxEvidence = []
        , taxCategory = Taxable
        , taxRate = Just (1 / 10)
        , taxableAmount = Just (Money JPY 100005)
        , taxAmount = Just (Money JPY 10001)
        , taxRule = Tax.transitionalRule
        , taxCounterparty = Just (i' 70)
        , taxTransactionDay = Just (fromGregorian 2027 3 1)
        , taxSupplierTotal = Just (Money JPY 110006)
        , taxAmountIncludedTotal = Just (Money JPY 110006)
        , taxAnswers = Just (Map.fromList [(c, True) | r <- ruleSetRules (rules made), c <- preconditions r])
        }


filing :: TaxPeriodId -> FiledTax -> TaxReturnInput
filing period tax =
    TaxReturnInput {
        returnKind = InitialReturn
        , returnTax = tax
        , returnPeriod = period
        , returnFiledOn = fromGregorian 2028 3 1
        , returnReport = Nothing
        , returnAmends = Nothing
        , returnReason = Nothing
        , returnDifferences = []
        }


-- | 同じ対象に当たりやすいよう、選択肢を少なくする。
taxCommands :: TaxMaterial -> CommitId -> BookState -> Gen [BookCommand]
taxCommands made name state =
    frequency
        [ (6, one' WriteTaxpayer attributes)
        , (6, one' WriteTax judgements)
        , (3, one' WriteTaxReturn returns)
        ,
            ( 1
            , one'
                AdoptPolicy
                ( ( \rounding' ->
                        Policy.AdoptPolicyVersion
                            Policy.defaultPolicyId
                            Policy.defaultPolicyContent {Policy.policyRounding = rounding'}
                            (fromGregorian 2027 1 1)
                  )
                    <$> elements [Up, HalfUp]
                    <*> why
                )
            )
        , (1, pure [WriteLegalRules (AdoptRuleSet (nextRules made))])
        ]
    where
        one' wrap = fmap (pure . wrap)
        why = elements (mapMaybe (either (const Nothing) Just . mkReason) ["理由一", "理由二"])
        attributes =
            oneof
                [ (\base' -> CorrectPeriodProfile (profile made) {profileBaseTaxableSales = Just (Money JPY base')})
                    <$> elements [9000000, 90000000]
                    <*> why
                , (\kind -> CorrectPeriodProfile (profile made) {profileConsumptionTax = kind})
                    <$> elements [TaxableBusiness, ExemptBusiness]
                    <*> why
                , pure (RecordPeriodProfile (otherProfile made))
                , ( \method ->
                        SelectConsumptionTaxMethod
                            (mainPeriod made)
                            (MethodSelection method Map.empty Nothing Nothing)
                  )
                    <$> elements [GeneralTaxation, SimplifiedTaxation]
                ]
        judgements =
            oneof
                [ AssessInputCredit (fresh name) (creditOf made) . at <$> chooseInt (2, 4)
                , (\old n -> ReassessInputCredit (fresh name) old (creditOf made) (at n))
                    <$> elements (i' 91 : map taxAssessmentId (allTaxAssessments (bookTax state)))
                    <*> chooseInt (2, 4)
                    <*> why
                , ( \status n ->
                        CheckRegistration
                            (RegistrationCheck (fresh name) (i' 70) "T1234567890123" True status (at n) "公表サイト")
                  )
                    <$> elements [RegistrationActive (fromGregorian 2023 10 1) Nothing, RegistrationUnknown]
                    <*> chooseInt (2, 4)
                ]
        returns =
            oneof
                [ (RecordTaxReturn (fresh name) . filing (mainPeriod made))
                    <$> elements [ConsumptionTax, ResidentTax]
                , pure
                    ( RecordTaxReturn
                        (fresh name)
                        (filing (mainPeriod made) IncomeTax) {
                            returnKind = AmendedReturn
                            , returnAmends = Just (i' 92)
                            , returnReason = Just "計算の誤り"
                            }
                    )
                ]


hasTaxAssessment, hasProfileChange :: Map CommitId Written -> Bool
hasTaxAssessment = wroteAny \case
    TaxEvent (TaxAssessed _) -> True
    TaxEvent (TaxReassessed {}) -> True
    _ -> False
hasProfileChange = wroteAny \case
    TaxpayerEvent (PeriodProfileCorrected _ _) -> True
    TaxpayerEvent (ConsumptionTaxMethodSelected _) -> True
    _ -> False
