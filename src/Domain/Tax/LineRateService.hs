{- | 明細に使う消費税の税率を決める（FR-TAX-002・FR-RUL-001）。

税率はコードに書かず、帳簿が採用した規則の、取引日に適用される版から選ぶ。買い手は売り手が請求書で使った税率に合わせ、
経過措置では前の税率が残るので、税率を指定することもできる。指定できるのは、その区分の規則のどれかの版にある税率だけである。
-}
module Domain.Tax.LineRateService
    ( LineTaxInput (..)
    , LineTaxError (..)
    , rateRule
    , decideLineTax
    , LineTaxRevision (..)
    , reviseLineTax
    )
where

import Control.Applicative ((<|>))
import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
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
    , inputInclusive :: Maybe Bool
    -- ^ なければ未確認
    , inputTaxAmount :: Maybe Integer
    }
    deriving stock (Data, Eq, Generic, Show)


data LineTaxError
    = NegativeTaxAmount Integer
    | -- | 税額を伴わない区分に税率を指定した
      RateOnUntaxed Rational
    | -- | 登録を確かめた日が、記録する日より後にある
      CheckedInFuture Day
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
    TreatmentUnconfirmed -> Nothing


{- | 取引日 @day@・明細金額 @amount@ の明細の消費税。税率と、省略した税額を補う。

採用した規則に取引日の税率がなければ、推測せずに未確認とする。相手方の登録も未確認とし、呼び手が取引先から補う。
-}
decideLineTax :: LegalRuleState -> Day -> Integer -> LineTaxInput -> Either LineTaxError LineTax
decideLineTax rules day amount input = do
    rate <- decideRate rules day (inputTreatment input) (inputRate input)
    withTaxAmount amount $
        LineTax
            (inputTreatment input)
            rate
            (inputInclusive input)
            (inputTaxAmount input)
            RegistrationUnconfirmed


-- | 税額を補う。記録した税額も、導出した税額も、負にはならない。
withTaxAmount :: Integer -> LineTax -> Either LineTaxError LineTax
withTaxAmount amount tax = case taxAmountOf tax amount of
    Just taxAmount | taxAmount < 0 -> Left (NegativeTaxAmount taxAmount)
    taxAmount -> Right tax {lineTaxAmount = taxAmount}


-- | 後から確かめた項目。'Nothing' は変えない。
data LineTaxRevision = LineTaxRevision {
    revisedTreatment :: Maybe TaxTreatment
    , revisedRate :: Maybe Rational
    , revisedInclusive :: Maybe (Maybe Bool)
    -- ^ 内側の 'Nothing' は、未確認に戻す
    , revisedTaxAmount :: Maybe Integer
    , revisedRegistration :: Maybe PartyRegistration
    }
    deriving stock (Eq, Show)


{- | 後から確かめた項目を、記録にある消費税 @current@ に重ねる。@today@ は記録する日。

区分か税率を変えたときと、税率が未確認のときは、税率を選び直す。それ以外で、記録した税率は変わらない。
税額は導出し直す。ただし、導出した額と違う税額が書いてあれば、それを残す。
-}
reviseLineTax
    :: LegalRuleState
    -> Day
    -> Day
    -> Integer
    -> Maybe LineTax
    -> LineTaxRevision
    -> Either LineTaxError LineTax
reviseLineTax rules day today amount current revision = do
    rate <-
        if keepsRate
            then Right (lineTaxRate before)
            else decideRate rules day treatment (revisedRate revision)
    traverse_ checkedBy (registrationCheckedOn registration)
    let
        revised = LineTax treatment rate inclusive Nothing registration
    withTaxAmount amount revised {lineTaxAmount = revisedTaxAmount revision <|> writtenAmount}
    where
        before = fromMaybe unconfirmedTax current
        treatment = fromMaybe (lineTaxTreatment before) (revisedTreatment revision)
        inclusive = fromMaybe (lineTaxInclusive before) (revisedInclusive revision)
        registration = fromMaybe (lineTaxRegistration before) (revisedRegistration revision)
        keepsRate =
            treatment == lineTaxTreatment before
                && isNothing (revisedRate revision)
                && isJust (lineTaxRate before)
        -- 導出した額と違う税額は、請求書などから書いたもの。税額を伴わない区分になったら残さない
        writtenAmount
            | mayCarryTax treatment
            , lineTaxAmount before /= calculateTaxAmount before amount =
                lineTaxAmount before
            | otherwise = Nothing
        checkedBy on = if on > today then Left (CheckedInFuture on) else Right ()


decideRate
    :: LegalRuleState -> Day -> TaxTreatment -> Maybe Rational -> Either LineTaxError (Maybe AppliedRate)
decideRate rules day treatment given = case (rateRule treatment, given) of
    (Nothing, Nothing) -> Right Nothing
    (Nothing, Just rate) -> Left (RateOnUntaxed rate)
    (Just rule, Nothing) -> Right (rateOfDay rules rule day)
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
