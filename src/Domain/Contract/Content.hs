-- | 契約の内容の値オブジェクト（設計書 6.34.1）。
module Domain.Contract.Content
    ( ContractId
    , ContractKind (..)
    , BillingCycle (..)
    , cycleMonths
    , PaymentTerms (..)
    , RenewalTerms (..)
    , ContractInput (..)
    )
where

import Data.Data (Data)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.Master.Counterparty (CounterpartyId)
import Domain.Shared.Id
import Domain.Shared.Money (Money (..))


type ContractId = Id 'KContract


-- | 契約の種類。表示と集計のための区分で、会計処理は決めない。
data ContractKind
    = LeaseContract
    | SubscriptionContract
    | InsuranceContract
    | LoanContract
    | ServiceContract
    | OtherContract
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 支払周期。月数で表す（月払い=1、年払い=12）。
newtype BillingCycle = BillingCycle Int
    deriving stock (Data, Eq, Generic, Ord, Show)


cycleMonths :: BillingCycle -> Int
cycleMonths (BillingCycle n) = n


-- | 定期支払の条件。金額は1回分。
data PaymentTerms = PaymentTerms {
    paymentAmount :: Money
    , paymentCycle :: BillingCycle
    , firstPaymentOn :: Day
    }
    deriving stock (Data, Eq, Generic, Show)


-- | 更新の条件。
data RenewalTerms
    = -- | 期間満了で終了する。
      NoRenewal
    | -- | 利用者が更新手続きをしないと終了する。
      ManualRenewal
    | -- | 解約を申し出ない限り、指定の月数だけ自動で更新される。
      AutoRenewal Int
    deriving stock (Data, Eq, Generic, Show)


-- | 利用者が入力する契約の内容。
data ContractInput = ContractInput {
    contractTitle :: Text
    , contractKind :: ContractKind
    , contractCounterparty :: Maybe CounterpartyId
    , contractStartsOn :: Day
    , contractEndsOn :: Maybe Day
    -- ^ 期間の定めがなければ 'Nothing'。
    , contractRenewal :: RenewalTerms
    , contractNoticeDays :: Int
    -- ^ 解約・更新拒否の申出期限（期間満了日の何日前までか）。0 以上。
    , contractPayment :: Maybe PaymentTerms
    , contractNote :: Maybe Text
    }
    deriving stock (Data, Eq, Generic, Show)
