-- | 予定の回と仕訳の対応付け（FR-SCH-006）：リクエストとレスポンス（Port）。
module Application.Port.Contract.MatchPayment
    ( MatchPaymentRequest (..)
    , MatchPaymentResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Contract.SettlementInput (BasisChoice)
import Domain.Contract.Schedule (LineKey)
import Domain.Contract.Settlement (SettlementPurpose)


data MatchPaymentRequest = MatchPaymentRequest {
    mpContract :: Text
    , mpPayment :: LineKey
    , mpEntry :: Text
    , mpParts :: [(SettlementPurpose, Int, Integer)]
    -- ^ 用途・明細の番号・金額。空なら、残っている利息と元本にちょうど同じ額の明細を当てる
    , mpBasis :: BasisChoice
    }
    deriving stock (Eq, Show)


newtype MatchPaymentResponse = MatchPaymentResponse {responseMatchedContract :: Text}
    deriving stock (Eq, Show)
