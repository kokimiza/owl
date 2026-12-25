-- | 課税期間の属性・締めの承認・耐用年数の見積りの入力（Port）。
module Application.Port.Resolve.Input.Period
    ( EstimateRequest (..)
    , toEstimateInput
    , AckRequest (..)
    , resolveAck
    , ProfileRequest (..)
    , PeriodProfileResponse (..)
    , resolveProfile
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Resolve.Error
import Application.Port.Resolve.Value (resolveDateRange, resolveReason)
import Domain.Asset (EstimateInput (..))
import Domain.Closing (Ack (..))
import Domain.LegalRule (ConsumptionTaxStatus, TaxpayerType, mkRuleSetVersion)
import Domain.Master.Counterparty (mkInvoiceRegistrationNumber)
import Domain.Period.FiscalYear (FiscalYearId (..))
import Domain.Shared.Money (functionalMoney)
import Domain.Taxpayer (Filing, InvoiceRegistration (..), PeriodProfile (..), mkTaxPeriodId)


-- | 定額法の見積り：耐用年数（月数）と残存価額。妥当性はドメインが判断する。
data EstimateRequest = EstimateRequest {
    erUsefulLifeMonths :: Int
    , erResidual :: Integer
    }
    deriving stock (Eq, Show)


toEstimateInput :: EstimateRequest -> EstimateInput
toEstimateInput request = EstimateInput (erUsefulLifeMonths request) (functionalMoney (erResidual request))


-- | 締めで承認する検証（警告・未実施）。承認には理由を必須とする。
data AckRequest = AckRequest {
    akCheck :: Text
    , akReason :: Text
    }
    deriving stock (Eq, Show)


resolveAck :: AckRequest -> Resolving Ack
resolveAck request = Ack (akCheck request) <$> resolved (resolveReason "reason" (akReason request))


{- | 課税期間の属性（記録と訂正で共有する、FR-TXP-002）。会計年度・規則の組の版は名前で指定し、
あるかどうかはドメインが確かめる。登録番号は形式だけをここで確かめる。
-}
data ProfileRequest = ProfileRequest {
    prPeriod :: Text
    , prFrom :: Day
    , prTo :: Day
    , prTaxpayerType :: TaxpayerType
    , prFiling :: Filing
    , prConsumptionTax :: ConsumptionTaxStatus
    , prInvoice :: Maybe (Text, Day)
    -- ^ 適格請求書発行事業者の登録番号と登録日（登録していなければ 'Nothing'）
    , prFiscalYear :: Text
    , prRules :: Text
    , prBaseTaxableSales :: Maybe Integer
    , prBaseSales :: Maybe Integer
    , prFilingExtension :: Int
    }
    deriving stock (Eq, Show)


newtype PeriodProfileResponse = PeriodProfileResponse {responsePeriod :: Text}
    deriving stock (Eq, Show)


resolveProfile :: ProfileRequest -> Resolving PeriodProfile
resolveProfile request =
    ( \period range invoice rules ->
        PeriodProfile {
            profilePeriod = period
            , profileRange = range
            , profileTaxpayerType = prTaxpayerType request
            , profileFiling = prFiling request
            , profileConsumptionTax = prConsumptionTax request
            , profileInvoice = invoice
            , profileFiscalYear = FiscalYearId (prFiscalYear request)
            , profileRules = rules
            , profileBaseTaxableSales = functionalMoney <$> prBaseTaxableSales request
            , profileBaseSales = functionalMoney <$> prBaseSales request
            , profileFilingExtension = prFilingExtension request
            }
    )
        <$> named mkTaxPeriodId (prPeriod request)
        <*> resolved (resolveDateRange (prFrom request) (prTo request))
        <*> maybe (pure NotRegistered) registration (prInvoice request)
        <*> named mkRuleSetVersion (prRules request)
    where
        named make raw = resolved (maybe (Left [MalformedReference raw]) Right (make raw))
        registration (raw, on) =
            (`Registered` on)
                <$> resolved (maybe (Left [InvalidRegistrationNumber raw]) Right (mkInvoiceRegistrationNumber raw))
