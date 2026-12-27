{- | 明細に使う消費税の税率を決める（FR-TAX-002・FR-RUL-001）。

税率はコードに書かず、帳簿が採用した規則の、取引日に適用される版から選ぶ。買い手は売り手が請求書で使った税率に合わせ、
経過措置では前の税率が残るので、税率を指定することもできる。指定できるのは、その区分の規則のどれかの版にある税率だけである。
-}
module Domain.Tax.LineRateService
    ( LineTaxInput (..)
    , LineTaxError (..)
    , rateRule
    , decideLineTax
    )
where

import Data.Data (Data)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)

import Data.Set qualified as Set

import Domain.LegalRule
    ( LegalRule (..)
    , LegalRuleState
    , RuleId
    , RuleValue (..)
    , checkedVersions
    , constantRuleId
    , latestAdoptedRule
    , ruleRef
    )
import Domain.Management.Tags


-- | 利用者が入力する、明細の消費税。
data LineTaxInput = LineTaxInput {
    inputTreatment :: TaxTreatment
    , inputRate :: Maybe Rational
    -- ^ 指定した税率。なければ取引日の規則から選ぶ
    , inputInclusive :: Bool
    , inputTaxAmount :: Maybe Integer
    }
    deriving stock (Data, Eq, Generic, Show)


data LineTaxError
    = NegativeTaxAmount Integer
    | -- | 税額を伴わない区分に税率を指定した
      RateOnUntaxed Rational
    | -- | 採用した規則に、その区分の取引日の税率がない
      RateUndecided Day
    | -- | 指定した税率が、その区分の規則のどの版にもない。ある税率を示す
      RateNotInRules Rational [Rational]
    deriving stock (Data, Eq, Generic, Show)


-- | 区分の税率を持つ規則。税額を伴わない区分にはない。
rateRule :: TaxTreatment -> Maybe RuleId
rateRule = \case
    StandardRated -> Just (constantRuleId "consumption-tax.rate.standard")
    ReducedFood -> Just (constantRuleId "consumption-tax.rate.reduced-food")
    ReducedNewspaper -> Just (constantRuleId "consumption-tax.rate.reduced-newspaper")
    NonTaxable -> Nothing
    NotSubjectToTax -> Nothing
    ExportExempt -> Nothing


-- | 取引日 @day@・明細金額 @amount@ の明細の消費税。税率と、省略した税額を補う。
decideLineTax :: LegalRuleState -> Day -> Integer -> LineTaxInput -> Either LineTaxError LineTax
decideLineTax rules day amount input = do
    rate <- decideRate rules day input
    let
        tax = LineTax (inputTreatment input) rate (inputInclusive input) (inputTaxAmount input)
        taxAmount = taxAmountOf tax amount
    if taxAmount < 0
        then Left (NegativeTaxAmount taxAmount)
        else Right tax {lineTaxAmount = Just taxAmount}


decideRate :: LegalRuleState -> Day -> LineTaxInput -> Either LineTaxError (Maybe AppliedRate)
decideRate rules day input = case (rateRule (inputTreatment input), inputRate input) of
    (Nothing, Nothing) -> Right Nothing
    (Nothing, Just rate) -> Left (RateOnUntaxed rate)
    (Just rule, Nothing) -> maybe (Left (RateUndecided day)) (Right . Just) (rateOfDay rules rule day)
    (Just rule, Just rate)
        | Just ruled <- rateOfDay rules rule day
        , appliedRate ruled == rate ->
            Right (Just ruled)
        | isKnown rate (knownRates rules rule) -> Right (Just (AppliedRate rate RateStated))
        | otherwise -> Left (RateNotInRules rate (Set.toAscList (knownRates rules rule)))
    where
        -- 規則を採用していない帳簿では、税率としてあり得る値かだけを確かめる
        isKnown rate known
            | Set.null known = 0 < rate && rate < 1
            | otherwise = rate `Set.member` known


-- | 取引日に適用される規則の税率。
rateOfDay :: LegalRuleState -> RuleId -> Day -> Maybe AppliedRate
rateOfDay rules rule day = do
    law <- latestAdoptedRule rule day rules
    rate <- percentageOf law
    pure (AppliedRate rate (RateByRule (ruleRef law)))


-- | 採用した規則の、確認済みの版にある税率。
knownRates :: LegalRuleState -> RuleId -> Set Rational
knownRates rules rule =
    Set.fromList (mapMaybe percentageOf (checkedVersions rule rules))


percentageOf :: LegalRule -> Maybe Rational
percentageOf law = case value law of
    Percentage rate -> Just rate
    _ -> Nothing
