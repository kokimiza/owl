-- | 予定の回から仕訳の候補を作る（FR-SCH-007）：リクエストとレスポンス（Port）。
module Application.Port.Contract.SettlePayment
    ( SettlePaymentRequest (..)
    , AmountPaid (..)
    , SettlePaymentResponse (..)
    )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Contract.SettlementInput (BasisChoice)
import Domain.Contract.Schedule (LineKey)
import Domain.Contract.Settlement (SettlementPurpose)


data SettlePaymentRequest = SettlePaymentRequest {
    spContract :: Text
    , spPayment :: LineKey
    , spPaidOn :: Day
    , spMoneyAccount :: Text
    , spAccounts :: [(SettlementPurpose, Text)]
    , spAmount :: AmountPaid
    , spDescription :: Maybe Text
    -- ^ 摘要。なければ契約の題名
    }
    deriving stock (Eq, Show)


data AmountPaid
    = AllOwed
    | -- | 足りない額を、法令の順序で充てる
      PartOwed Integer
    | Itemized (NonEmpty (SettlementPurpose, Integer)) BasisChoice
    deriving stock (Eq, Show)


data SettlePaymentResponse = SettlePaymentResponse {
    responseSettledContract :: Text
    , responseSettlingEntry :: Text
    }
    deriving stock (Eq, Show)
