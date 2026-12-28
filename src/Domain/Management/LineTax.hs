{- | 明細の消費税（設計書 6.24.1、FR-TAX-002）。

明細は、区分と、使った税率とその根拠、税込か税抜か、税額、相手方の登録番号とその確認を持つ。
分からない項目は未確認と記録し、記帳を止めない。未確認の項目を、確認済みや対象外として示さない（FR-JNL-015）。
後から確かめた値は、割当の変更として前の値と理由を残す（"Domain.Tax.LineRateService" の reviseLineTax）。

税率は法令の規則のデータから選んで記録する（"Domain.Tax.LineRateService"）ので、
規則が改正されても、記録した明細の税率と税額は変わらない。申告の計算は税務の集約が担う。
-}
module Domain.Management.LineTax
    ( TaxTreatment (..)
    , isTaxable
    , RateBasis (..)
    , AppliedRate (..)
    , LineTax (..)
    , taxRateOf
    , calculateTaxAmount
    , taxAmountOf
    , mayCarryTax
    , isConsistentTax
    , PartyRegistration (..)
    , registrationOnFile
    , registrationNumber
    , registrationCheckedOn
    , unconfirmedTax
    , TaxItem (..)
    , unconfirmedItems
    )
where

import Control.Applicative ((<|>))
import Data.Data (Data)
import Data.Maybe (isNothing)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Domain.LegalRule.Ref (LegalRuleRef)
import Domain.Master.Counterparty (CounterpartyInput (..), InvoiceRegistrationNumber)


-- | 消費税の区分。税率は持たない（同じ区分でも、取引日と経過措置で変わる）。
data TaxTreatment
    = StandardRated
    | -- | 飲食料品（酒類・外食を除く）
      ReducedFood
    | -- | 定期購読の新聞
      ReducedNewspaper
    | NonTaxable
    | NotSubjectToTax
    | ExportExempt
    | -- | どの区分か確かめていない
      TreatmentUnconfirmed
    deriving stock (Bounded, Data, Enum, Eq, Generic, Ord, Show)


-- | 税額を伴う区分か。
isTaxable :: TaxTreatment -> Bool
isTaxable = \case
    StandardRated -> True
    ReducedFood -> True
    ReducedNewspaper -> True
    NonTaxable -> False
    NotSubjectToTax -> False
    ExportExempt -> False
    TreatmentUnconfirmed -> False


-- | 税額を伴うか、伴わないと確かめていない区分か。
mayCarryTax :: TaxTreatment -> Bool
mayCarryTax treatment = isTaxable treatment || treatment == TreatmentUnconfirmed


-- | 税率の根拠。
data RateBasis
    = -- | 取引日に適用される規則
      RateByRule LegalRuleRef
    | -- | 利用者の指定（売り手の請求書の税率・経過措置など。取引日の規則とは違う）
      RateStated
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 使った税率（消費税と地方消費税の合計）と、その根拠。
data AppliedRate = AppliedRate {
    appliedRate :: Rational
    , rateBasis :: RateBasis
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


data LineTax = LineTax {
    lineTaxTreatment :: TaxTreatment
    , lineTaxRate :: Maybe AppliedRate
    -- ^ 使った税率。税額を伴わない区分にはなく、ほかの区分になければ未確認
    , lineTaxInclusive :: Maybe Bool
    -- ^ 明細金額が税込か（'True'）税抜か（'False'）。なければ未確認
    , lineTaxAmount :: Maybe Integer
    -- ^ 税額。入力がなければ税率から導出して示す。導出もできなければ未確認
    , lineTaxRegistration :: PartyRegistration
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


{- | 取引の相手方の、適格請求書発行事業者の登録。

番号が書いてあることと、公表の情報で確かめたことは別の事実である。登録がないことも、確かめて初めて言える。
取引の日に登録があったかの判定は、税務の集約が担う（"Domain.Tax.Registration"）。
-}
data PartyRegistration
    = RegistrationUnconfirmed
    | -- | 番号は分かっているが、確かめていない
      RegistrationWritten InvoiceRegistrationNumber
    | -- | 番号と、確かめた日
      RegistrationConfirmed InvoiceRegistrationNumber Day
    | -- | 登録がないことと、確かめた日
      RegistrationAbsent Day
    deriving stock (Data, Eq, Generic, Ord, Show)


-- | 取引先のマスタにある登録番号と、確かめた日。番号がないだけでは、登録がないとはしない。
registrationOnFile :: CounterpartyInput -> PartyRegistration
registrationOnFile party = case (counterpartyRegistration party, counterpartyInvoiceCheckedOn party) of
    (Just number, Just on) -> RegistrationConfirmed number on
    (Just number, Nothing) -> RegistrationWritten number
    (Nothing, _) -> RegistrationUnconfirmed


registrationNumber :: PartyRegistration -> Maybe InvoiceRegistrationNumber
registrationNumber = \case
    RegistrationUnconfirmed -> Nothing
    RegistrationWritten number -> Just number
    RegistrationConfirmed number _ -> Just number
    RegistrationAbsent _ -> Nothing


-- | 登録の有無を確かめた日。確かめていなければない。
registrationCheckedOn :: PartyRegistration -> Maybe Day
registrationCheckedOn = \case
    RegistrationUnconfirmed -> Nothing
    RegistrationWritten _ -> Nothing
    RegistrationConfirmed _ on -> Just on
    RegistrationAbsent on -> Just on


-- | どの項目も確かめていない消費税の記録。
unconfirmedTax :: LineTax
unconfirmedTax = LineTax TreatmentUnconfirmed Nothing Nothing Nothing RegistrationUnconfirmed


-- | 明細の消費税の項目（FR-JNL-015）。
data TaxItem = TreatmentItem | RateItem | InclusiveItem | AmountItem | RegistrationItem
    deriving stock (Bounded, Enum, Eq, Ord, Show)


-- | 明細金額 @amount@ の明細で、確かめていない項目。税額を伴わない区分に、税率・税込か税抜か・登録番号は要らない。
unconfirmedItems :: LineTax -> Integer -> [TaxItem]
unconfirmedItems tax amount
    | mayCarryTax (lineTaxTreatment tax) = filter isUnconfirmed [minBound .. maxBound]
    | otherwise = []
    where
        isUnconfirmed = \case
            TreatmentItem -> lineTaxTreatment tax == TreatmentUnconfirmed
            RateItem -> isNothing (lineTaxRate tax)
            InclusiveItem -> isNothing (lineTaxInclusive tax)
            AmountItem -> isNothing (taxAmountOf tax amount)
            RegistrationItem -> isNothing (registrationCheckedOn (lineTaxRegistration tax))


{- | 記録として矛盾がないか。税額を伴う区分だけが税率を持ち、税率は 0 と 1 の間で、税額は負でない。
税額を伴わないと分かっている区分に、税額はない。
-}
isConsistentTax :: LineTax -> Bool
isConsistentTax tax =
    all isPossibleRate (taxRateOf tax) && all isPossibleAmount (lineTaxAmount tax)
    where
        isPossibleRate rate = isTaxable (lineTaxTreatment tax) && 0 < rate && rate < 1
        isPossibleAmount amount
            | mayCarryTax (lineTaxTreatment tax) = amount >= 0
            | otherwise = amount == 0


taxRateOf :: LineTax -> Maybe Rational
taxRateOf = fmap appliedRate . lineTaxRate


-- | 明細金額から税額を導出する（円未満は四捨五入）。税額を伴わない区分は零。税率か、税込か税抜かが未確認なら導出できない。
calculateTaxAmount :: LineTax -> Integer -> Maybe Integer
calculateTaxAmount tax amount
    | not (mayCarryTax (lineTaxTreatment tax)) = Just 0
    | otherwise = derived <$> taxRateOf tax <*> lineTaxInclusive tax
    where
        derived rate inclusive =
            let
                raw =
                    if inclusive
                        then fromIntegral amount * rate / (1 + rate)
                        else fromIntegral amount * rate
            in
                floor (raw + 1 / 2)


-- | 明細の税額。記録した税額があればそれを、なければ明細金額から導出した額を使う。どちらもなければ未確認。
taxAmountOf :: LineTax -> Integer -> Maybe Integer
taxAmountOf tax amount = lineTaxAmount tax <|> calculateTaxAmount tax amount
