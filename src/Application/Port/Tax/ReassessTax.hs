-- | 税務判定の再評価（@owl tax reassess@、FR-TAX-014）：リクエストとレスポンス（Port）。
module Application.Port.Tax.ReassessTax
    ( ReassessTaxRequest (..)
    , ReassessTaxResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Tax.AssessTax (TaxContentRequest)


-- | 対象と課税期間は元の判定から引き継ぐ。
data ReassessTaxRequest = ReassessTaxRequest {
    rtPrevious :: Text
    , rtContent :: TaxContentRequest
    , rtReason :: Text
    }
    deriving stock (Eq, Show)


-- | 新しい判定と、置き換えた元の判定（残る）の短縮 ID。
data ReassessTaxResponse = ReassessTaxResponse {
    responseTaxReassessment :: Text
    , responseReplacedTaxAssessment :: Text
    }
    deriving stock (Eq, Show)
