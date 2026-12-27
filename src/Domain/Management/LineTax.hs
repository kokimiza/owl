{- | 明細の消費税（設計書 6.24.1、FR-TAX-002）。

明細は、区分と、使った税率とその根拠を持つ。税率は法令の規則のデータから選んで記録する（"Domain.Tax.LineRateService"）ので、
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
    )
where

import Data.Data (Data)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)

import Domain.LegalRule.Ref (LegalRuleRef)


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
    -- ^ 使った税率。税額を伴わない区分にはない。
    , lineTaxInclusive :: Bool
    -- ^ 明細金額が税込か（'True'）税抜か（'False'）
    , lineTaxAmount :: Maybe Integer
    -- ^ 税額。入力がなければ税率から導出して示す
    }
    deriving stock (Data, Eq, Generic, Ord, Show)


taxRateOf :: LineTax -> Maybe Rational
taxRateOf = fmap appliedRate . lineTaxRate


-- | 明細金額から税額を導出する（円未満は四捨五入）。税率のない明細は零。
calculateTaxAmount :: LineTax -> Integer -> Integer
calculateTaxAmount tax amount = case taxRateOf tax of
    Nothing -> 0
    Just rate ->
        let
            raw =
                if lineTaxInclusive tax
                    then fromIntegral amount * rate / (1 + rate)
                    else fromIntegral amount * rate
        in
            floor (raw + 1 / 2)


-- | 明細の税額。記録した税額があればそれを、なければ明細金額から導出した額を使う。
taxAmountOf :: LineTax -> Integer -> Integer
taxAmountOf tax amount = fromMaybe (calculateTaxAmount tax amount) (lineTaxAmount tax)
