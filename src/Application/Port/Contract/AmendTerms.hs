-- | 返済の条件の変更（FR-SCH-005）：リクエストとレスポンス（Port）。
module Application.Port.Contract.AmendTerms
    ( AmendTermsRequest (..)
    , AmendTermsResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Application.Port.Contract.TermsInput (ChangeInput)


data AmendTermsRequest = AmendTermsRequest {
    amtContract :: Text
    , amtEffectiveOn :: Day
    , amtChange :: ChangeInput
    , amtReason :: Text
    }
    deriving stock (Eq, Show)


newtype AmendTermsResponse = AmendTermsResponse {responseAmendedContract :: Text}
    deriving stock (Eq, Show)
