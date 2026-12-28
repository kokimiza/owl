-- | 課税期間ごとの納税者の属性（設計書 6.18.1, FR-TXP-002）。値オブジェクトと、その自己検証。
module Domain.Taxpayer.Profile
    ( TaxPeriodId
    , mkTaxPeriodId
    , taxPeriodText
    , Filing (..)
    , ConsumptionTaxStatus (..)
    , InvoiceRegistration (..)
    , PeriodProfile (..)
    , ProfileRecord (..)
    , overlapsProfile
    , isCalendarYearPeriod
    , isBusinessPeriod
    , hasConsistentBusinessStatus
    , hasValidBaseAmounts
    )
where

import Data.Data (Data)
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import GHC.Generics (Generic)

import Domain.LegalRule (ConsumptionTaxStatus (..), RuleSetVersion, TaxpayerType (..))
import Domain.Master.Counterparty (InvoiceRegistrationNumber)
import Domain.Period.FiscalYear (FiscalYearId)
import Domain.Shared.DateRange (DateRange, rangeEnd, rangeStart)
import Domain.Shared.Money (Currency (..), Money (..))
import Domain.Shared.Reason (Reason)
import Domain.Shared.TaxPeriod


data Filing
    = BlueReturn
    | WhiteReturn
    | -- | 事業をしていないので、青色申告・白色申告のどちらでもない（FR-TXP-006）
      NoBusinessFiling
    deriving stock (Bounded, Data, Enum, Eq, Generic, Show)


-- | 適格請求書発行事業者の登録（登録番号と登録日）。
data InvoiceRegistration = Registered InvoiceRegistrationNumber Day | NotRegistered
    deriving stock (Data, Eq, Generic, Show)


-- | 課税期間ごとの納税者の属性（FR-TXP-002）。値オブジェクト。
data PeriodProfile = PeriodProfile {
    profilePeriod :: TaxPeriodId
    , profileRange :: DateRange
    , profileTaxpayerType :: TaxpayerType
    , profileFiling :: Filing
    , profileConsumptionTax :: ConsumptionTaxStatus
    , profileInvoice :: InvoiceRegistration
    , profileFiscalYear :: FiscalYearId
    , profileRules :: RuleSetVersion
    -- ^ この課税期間の判定に使う規則の組の版（帳簿が採用したもの。TP5）
    , profileBaseTaxableSales :: Maybe Money
    -- ^ 基準期間の課税売上高（消費税）。分からなければ 'Nothing'（判定は要確認）
    , profileBaseSales :: Maybe Money
    -- ^ 基準期間の売上高（電子帳簿保存法。非課税売上を含む）。分からなければ 'Nothing'
    , profileFilingExtension :: Int
    -- ^ 確定申告書の提出期限の延長の月数（法人。延長していなければ 0）
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 属性の記録。訂正は理由を持つ新しい記録で、前の記録を残す（TP2）。
data ProfileRecord = ProfileRecord {
    recordedProfile :: PeriodProfile
    , recordedCorrection :: Maybe Reason
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 二つの課税期間の期間が重なる（TP1）。
overlapsProfile :: PeriodProfile -> PeriodProfile -> Bool
overlapsProfile a b =
    rangeStart (profileRange a) <= rangeEnd (profileRange b)
        && rangeStart (profileRange b) <= rangeEnd (profileRange a)


-- | 事業者としての課税期間か。事業をしていない個人の課税期間は、事業の規則では判定しない（FR-TXP-006）。
isBusinessPeriod :: PeriodProfile -> Bool
isBusinessPeriod p = profileTaxpayerType p /= NonBusinessIndividual


-- | 納税者の種類と、事業者だけが持つ属性（申告の種類・消費税の課税状態・インボイスの登録）が食い違わないか。
hasConsistentBusinessStatus :: PeriodProfile -> Bool
hasConsistentBusinessStatus p
    | isBusinessPeriod p =
        profileFiling p /= NoBusinessFiling && profileConsumptionTax p /= NotInBusiness
    | otherwise =
        profileFiling p == NoBusinessFiling
            && profileConsumptionTax p == NotInBusiness
            && profileInvoice p == NotRegistered


-- | 個人の課税期間は暦年。法人は事業年度なので常に真。
isCalendarYearPeriod :: PeriodProfile -> Bool
isCalendarYearPeriod p = profileTaxpayerType p == Corporation || isCalendarYear
    where
        (y, _, _) = toGregorian (rangeStart (profileRange p))
        isCalendarYear =
            rangeStart (profileRange p) == fromGregorian y 1 1
                && rangeEnd (profileRange p) == fromGregorian y 12 31


-- | 基準期間の値は円で、負でない。
hasValidBaseAmounts :: PeriodProfile -> Bool
hasValidBaseAmounts p = all valid (profileBaseTaxableSales p) && all valid (profileBaseSales p)
    where
        valid m = currency m == JPY && minor m >= 0
