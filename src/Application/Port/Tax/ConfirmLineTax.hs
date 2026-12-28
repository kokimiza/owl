-- | 後から確かめた、明細の消費税の項目の記録（FR-JNL-015）：リクエストとレスポンス（Port）。
module Application.Port.Tax.ConfirmLineTax
    ( ConfirmLineTaxRequest (..)
    , RegistrationRequest (..)
    , ConfirmLineTaxResponse (..)
    )
where

import Data.Text (Text)
import Data.Time.Calendar (Day)

import Domain.Management.Tags (TaxTreatment)


-- | @clLine@ は確定した仕訳の明細（@JE-xxxxxxxx/n@）。指定しない項目は変えない。
data ConfirmLineTaxRequest = ConfirmLineTaxRequest {
    clLine :: Text
    , clTreatment :: Maybe TaxTreatment
    , clRate :: Maybe Rational
    , clInclusive :: Maybe (Maybe Bool)
    -- ^ 内側の 'Nothing' は、未確認に戻す
    , clTaxAmount :: Maybe Integer
    , clRegistration :: Maybe RegistrationRequest
    , clReason :: Text
    }
    deriving stock (Eq, Show)


-- | 相手方の登録。番号と確かめた日、または、登録がないことを確かめた日。
data RegistrationRequest
    = NumberRequest Text (Maybe Day)
    | NotRegisteredRequest Day
    deriving stock (Eq, Show)


newtype ConfirmLineTaxResponse = ConfirmLineTaxResponse {responseTaxLine :: Text}
    deriving stock (Eq, Show)
