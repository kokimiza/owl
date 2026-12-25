-- | 返済の条件の登録（FR-SCH-001）：リクエストとレスポンス（Port）。
module Application.Port.Contract.AgreeTerms
    ( AgreeTermsRequest (..)
    , AgreeTermsResponse (..)
    )
where

import Data.Text (Text)

import Application.Port.Contract.TermsInput (TermsInput)


data AgreeTermsRequest = AgreeTermsRequest {
    atContract :: Text
    , atTerms :: TermsInput
    }
    deriving stock (Eq, Show)


newtype AgreeTermsResponse = AgreeTermsResponse {responseAgreedContract :: Text}
    deriving stock (Eq, Show)
