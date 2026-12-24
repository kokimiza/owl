-- | 納税者の登録（FR-TXP-001）：リクエストとレスポンス（Port）。
module Application.Port.Taxpayer.RegisterTaxpayer
    ( RegisterTaxpayerRequest (..)
    , RegisterTaxpayerResponse (..)
    )
where

import Data.Text (Text)


data RegisterTaxpayerRequest = RegisterTaxpayerRequest {
    rtxLegalName :: Text
    , rtxBusinessName :: Maybe Text
    }
    deriving stock (Eq, Show)


newtype RegisterTaxpayerResponse = RegisterTaxpayerResponse {responseTaxpayer :: Text}
    deriving stock (Eq, Show)
